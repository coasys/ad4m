# ad4m-identity-client — agent guide

The master-key side of `did:scid:coasys:1` for apps.
The executor holds device keys only; an app (the desktop custody service `ad4m-custody`, the phone's
`ad4m-phone-custody`, later the auth domain) holds the words and master keys through this crate, builds the events, and
lets its executor co-sign and publish them. No custody key: no service keeps a copy of a
master key for the person.

| File | What |
|---|---|
| `src/lib.rs` | `Clock`, `Random` (the surface passes both: no clock or randomness of its own), `SystemClock` (not wasm32), `OsRandom`, `RandomRng` (a `Random` as the core's seal RNG), `ClientError` |
| `src/secret.rs` | `Secret<T>`: zeroed on drop, `Debug` prints `<redacted>`, no `Serialize`, no `Clone` |
| `src/vault.rs` | `Vault`, `Unlocked` (one unlock per flow, `MasterUse::ttl_s`: a link's lasts `OFFER_TTL_S + CONFIRM_GRACE_S`, so `confirm` works through the store's grace; a revocation's, an unlink's, a master-key push's and a record signing's 300 s; a vault passes `why` to `Unlocked::new`), `MasterSigner` (`Signer` + `index` + `seal_self`: the key seals itself into an inbox `master` body), `KeySigner` (a master key in memory, for a surface's vault too), `MasterUse` (`Link`, `Revoke`, `Unlink`, `SendMaster`, `Record`), `VaultError`, `PendingPush`; the trait has `store_master`, `unlock`, the proven holder fact kept beside the key (`keep_holder_fact(fact, epoch)`: keeps a fact only while the custody epoch is still `epoch` and the kept index is the fact's, answers `false` otherwise, durable on `true`; `holder_fact(scid)`; a forget and a store or promote at another index drop it), the custody epoch (`custody_epoch`, `reserve_removal`, which moves it and changes nothing else, `forget_master_at`), the pending incept of a `create` (`store_pending_incept`, `pending_incepts`, `incept_published`) the retry list of master-key pushes (`keep_push`, `pending_pushes`, `push_done`), the marks of the identity's record, a `record::Seen`, holder fact counters included (`record_seen`; `mark_record_seen`, which only raises them; `record_seen_reset`), the mark: the seq and event hash of the highest log head the master key was used at (`head_used`; `mark_head_used`, a compare-and-set that only raises it, to a head whose log holds it: `false` for another hash at its seq and for a higher head whose log does not hold it, `true` and no change for a lower head), and the master-signed event whose publish no log showed yet, one per identity (`keep_publish`, `pending_publish`, `publish_done`), marked when its publish was refused (`mark_publish_refused`, `publish_refused`), `master_index` (no unlock; authenticated, from the item: the index sealed with the key, `None` when the vault keeps no key or cannot tell its index), `keeps_master` (no unlock; `false` only when the vault looked and keeps none, an error when it cannot look, `true` for a key that does not open) and `forget_master_at(scid, epoch)` (a compare-and-delete: forgets the kept key only while the custody epoch is still `epoch`, answers `Forgot::{Forgot, Kept(kept)}`, `Forgot` also when none was kept; a staged key stays; a caller never forgets on a `master_index` of `None`); the kept key never goes back a generation — `store_master` and `promote_master` answer `Stored::{Stored{epoch}, AlreadyNewer{kept}}` (`epoch`: the custody epoch that write moved to), a kept key at a higher index is never replaced by a lower one (`promote` then discards the staged key; `NotFound` when none is staged at `index`), and everything reporting a held master names the index the vault keeps; the staging of a rotation's key (`stage_master(scid, index, secret, owner: &StageToken)`: durable, never signs, not given by `unlock`, replaces a staged key at `index` or an earlier one and is refused `VaultError::StagedNewer` over a later one, which a rotation that landed may still need, the owner token kept beside it; `staged_index`, no unlock; `discard_staged(scid, index, owner: Option<&StageToken>)`: forgets the staged key at `index` only when `owner` is `None` or matches its token, else a no-op; `StageToken`: 16 opaque bytes a rotating flow draws once, not secret, so a flow discards only the key it staged and never one another app on the computer staged after it); `vault_id(scid)` (no unlock; the `VaultId` of this physical vault for the identity: 16 random bytes drawn once from the OS source under the cross-process lock, durable, the same for every device key, handle and process on the store, kept across a forget of the key; a store that keeps a key but cannot read its id answers an error, never a fresh id; every `holdsMaster: true` names it, and the only-copy check counts distinct ids); `VAULT_NOTE` (`"vault"`: the reserved key under which `custody_note`/`swap_custody_note` keep the vault's own note, the releases of removals that empty it; a vault keeps it like any device key id, no trait change); `MemoryVault` (tests and feature `test-vault`, never in a release build) |
| `src/store.rs` | feature `store`: `ViaStore`, an `ExecutorRpc` over the identity store's HTTPS routes for a device with no executor of its own (the phone), so `ViaExecutor<ViaStore>` runs the flows unchanged. Ports the caller supplies: `HttpClient` (one request in, one reply out — the surface owns TLS; no transport here), the device key `Signer` (signs `X-Coasys-Request`, `X-Coasys-Inbox`, claims), `EncKey` from `src/enc.rs` (opens inbox messages, unwraps record keys; `SoftEncKey` is the software version; `take_master` runs `enc::take_from`, the open, check and choice `WithEncKey` runs, then deletes what it says to drop), `Clock`/`Random`, `StoreEndpoint` (the store URL and the trusted store keys, as `identity.storeKeys`; the app ships the keys pinned, never takes them from the store), and `LogCheckpoints` (`with_checkpoints`; the per-identity accepted heads, in memory by default — persist it so a restart still refuses an older or a beside log). A pre-join inbox read is signed by the device key and carries no `r` (the address is H(`sign`, `r`)); it names one trusted store key and, on `403 store`, the next one (the store rotates its key), as on the executor; a ticket opens only with the device string's `r`, which also goes into the match code, and nothing sent to the store carries it. `recordPut` answers the store's `{version, receipt}` with the envelope's `sig`; `signHolderFact` is signed by the device key. A claim is held (`needsAccept`) until `identity.acceptJoin`; the identity is set only by an accepted claim whose admitted log lists the device key, or by publishing an incept that lists it, never by the store's key index. The app persists `ViaStore::identity()` and passes it back to `new`; held claims are in memory. One nobody accepted is dropped `OFFER_TTL_S + CONFIRM_GRACE_S` after it was made (by `Clock`), as a cancelled one is, and `identity.inbox` takes no further ticket while 3 wait for an accept (the executor's `MAX_HELD_TICKETS`). A call decides on the claim as it is after its store reads, so one cancelled meanwhile neither binds nor is answered, also when the same offer was claimed again: that is another claim, which the person has not accepted. Methods the phone has no use for (`resolve`, `rekey`, …) answer `501 not-served`. With no trusted store key, every call that signs or commits answers `no-store-keys` before it runs (`SIGNS_OR_COMMITS`); unsigned reads still answer. `cancelJoin` also cancels while the log cannot be read. The joined inbox is read over its pages, at most `INBOX_PAGES_PER_ROUND` and `MAX_INBOX_ROUND_BYTES`. `ViaStore` has no timer: `HttpClient` owns the timeouts. A pre-join ticket stays in the store when it is signed past the log read (`Behind`) or its claim gets no answer, a `429` or a `5xx`. `publish` answers a failure to confirm an accepted append as `503`, never as a refusal. The module's docs hold the full method → route table |
| `src/executor.rs` | `ExecutorRpc` (one RPC call, and `keys`, which every wrapping transport forwards), `KeyCalls` (the calls that answer a secret key, typed as a `Secret`: `take_master`, by default a refusal, and `unwrap_record_key`, by default the executor's `identity.unwrapRecordKey`. A key that the app's own enc key opens is never a JSON string. The executor-wallet fallback is: the record key crosses as JSON, which is decoded and wiped), `ViaExecutor` (the typed `identity.*` calls the flows make: status (`IdentityStatus`, with the executor's `store: Option<StoreInfo>`), log, cosignIncept, publish, openOffer, offers, inboxPut, take_master (`TakenMaster`, its secret a `Secret`; only `WithEncKey` or a phone's `ViaStore` answers it, the executor has no such call), inbox (`waiting_masters`: the ids of the messages of kind `master`; only `WithEncKey` or a phone's `ViaStore` names a kind), inboxAck, record, recordPut (`RecordStored`: version, the envelope's `sig`, receipt; and `record_with`/`record_put_with`, which pass a store request the master key signed: the restore's reads and writes before this device is in the log), unwrapRecordKey, signHolderFact (the executor signs, with its device key, whether this device keeps the master key and the fact's counter `n` that the caller names, for the custody service only, and the client takes only its `sig` into the fact it asked for: a 403 answers `None`, so a caller that is not custody writes no fact and its flow goes on; a fact that says it keeps one also names the vault id), requests, postRequest, deleteRequest, keyOwner (`KeyOwner`: the key index's identity of a key), claimOffer (`OfferClaimed`; the restore claims its own offer), acceptJoin, cancelJoin); feature `ws`: `ExecutorRpc` for `ad4m-client`'s `WsRpcClient` |
| `src/enc.rs` | This device's enc key (a desktop's custody service, a phone's keystore): `EncKey` (`enc`, `open` an inbox message, `unwrap_record_key`; `EncOpenError::Unavailable` when the key is locked, `Sealed` when the text is not for it), `SoftEncKey` (an X25519 key in memory), `SealedInboxMessage` (`identity.inboxSealed`, custody-only, params `{}`: the device's inbox as the store keeps it), `take_from` (crate, also `ViaStore`'s `take_master`: oldest first, the first master the device's own fold says holds; drops what is stale, wrongly signed or sealed elsewhere; a message signed past the fold's head stays; a locked key drops nothing), `WithEncKey` (an `ExecutorRpc` adapter: gives `take_master` and `unwrap_record_key` typed from the app, answers `identity.inbox` there, puts its `enc` into `identity.status` (`deviceEnc`), `custodyStatus`, `prepareDevice` and a `claimOffer` with `canKeepMaster`; the executor sees only sealed text) |
| `src/request.rs` | (crate) the log folded, the store the executor accepted the head from, the master key's position at the head, `master_request` (a store request the master key signs), `master_log_of`, `master_log_ending`, `master_log_for`, `master_log_accepting` (`master_log_of` that first asks the caller's condition of the log, so a refused log raises no mark and forgets no kept event) and `check_used` (the log refused unless it holds the event the master key was used at, and the one it signed that no log showed, each at its seq), `publish_by_master` (the publish of an event a master key signed, `create`'s incept aside), `mark_published` |
| `src/record.rs` | The private details record, the one place that opens, merges and writes it: `read` (the executor's `{record, receipt}` answer, the receipt checked against the store key of the head the executor accepted — `store_of` — and the envelope's writer at the receipt's seq, its entry's key unwrapped by the executor, decrypted here; the vault's `Seen` of the identity goes into every read, which refuses an older record (`ServedRecordVersion` for a lower version, `ClientError::Record` with `Backdated`, `StaleAttestation` or `StaleHolderFact`, as for `KelHash` or any other receipt that does not hold) and raises it only when the record opens; a write, device or master-signed, raises the version, receipt seq, attestation `n` and holder fact counters once its answer proves it (`proven`: the version written, and `verify_receipt` on the envelope with the answered `sig`, against the log read again when the receipt's seq is past it; else `WriteReceipt` and no mark), and goes over no record older than the marks, a distrusted writer's included; a device write copies the attestation that counts, and only a master-signed write makes one, with a counter one above the vault's mark), `merge` (the `Change`s, then the entries and pending revocations of keys no longer valid at the head go), `write` (newest version + changes, sealed to the log's readers as the next version; a stale version or changed readers read and merge again, at most 4 times, then `RecordBusy`; a `HoldsMaster` for a device the record does not list is refused `NotListed`), `write_if` (`write` while a `Precondition` holds on the version it builds on, checked again on every version read after a stale one); a newest version whose writer a `since` refuses (K17) makes `read` and `read_as` answer `RecordError::Distrusted`, and every write goes over it (see Rules); `Change::HoldsMaster` clears an entry's `masterIndex` and `vault`, `Change::Holds { key_id, index, vault }` sets `holdsMaster: true` with both and moves every other `true` entry on that vault with a lower or no index to `index` (one vault keeps one key), `Change::VaultEmptied { vault }` sets every entry naming that vault to `false`, `Change::Describe { key_id, entry }` writes a listed device's descriptive fields and keeps its holding and holder fact (one not listed starts `false`), for a write that cannot say whether the device holds the key; `Change::NotSent { key_id, index }` (a push that failed) sets `holdsMaster: false` unless the entry says the device holds `index` or a later master, `Change::HolderFact { kept }` sets this device's own word with the vault id when it keeps a key, in its entry of the version the write builds on (`NotListed` without one): with `kept` `None` the executor's device signs "keeps none" in the write (a caller that is not custody leaves the entry's fact as it was), with `n` one above the highest of that entry's verified fact, the vault's mark for the device and the vault's proven fact; with `Some(index)` nothing is signed and the vault's proven fact for that index goes in unchanged (none kept: the entry's fact stays), refused `HolderFactSuperseded` where the entry's fact is at least as new and says otherwise; a `Change::Device` without a fact, or with a lower `n`, keeps the fact the entry had; `read_as` refuses a log of another identity than the one named; `read_as`/`write_as` take a `Reader`: `Executor` (as `read`/`write`), `Master` (the device key signs the read and the record opens as for `Executor`; the master key the vault keeps signs the envelope and the write request, taken from the `Unlocked` right before each signature, so an unlock that expired while the write was reading signs nothing — the re-attesting write a device holding the new master makes), or `Recovery` (the words' recovery secret opens the `recovery` entry, and the current master signs the envelope and the store requests). A device write keeps the recovery key and its attestation, and is refused `RecoveryNeedsReattest` while the stored pair is stale after a rotation, since it would seal the record without the key; only a master-signed write installs, replaces (a key it is given other than the stored one) or drops it — it attests the stored key again when the pair is stale; a write checks the holder facts of the record it is about to put against the vault's marks, so it never puts back one older than a fact already seen |
| `src/flows/create.rs` | `CreateFlow` (words shown, as `CreateScreen::ShowWords(Secret<Vec<String>>)`, zeroed on drop → two typed back → `finish`): master #0, `incept` listing the executor's key as `d1`, `identity.cosignIncept`, fold, the vault keeps master #0 and the co-signed incept, then `identity.publish`; `resume` publishes a kept incept again after a failed or unanswered publish; then record version 1 with the words' recovery key, listing this device (`finish`'s `DeviceEntry`) as `d1` with `holdsMaster: true`, `masterIndex` 0, the vault's `vault_id` and its holder fact, proven by master #0 under the custody epoch that this create's own store moved to (`Created::record`; a finished-again create stores #0 again only while the vault still keeps #0; for a caller that is not custody the entry has none; where the vault refuses the proof (custody moved) yet keeps #0 with no proven fact, the entry is `holdsMaster: false` with no fact; any other failure to sign is that write's failure). A failure after the publish, the vault id included, lands in `Created::record`: the identity is made |
| `src/flows/rotate.rs` | `rotate` (a `rotate` that was sent and is not in the log spends its master: the next build goes past it with two `rotate`s in one append, `ad4m_identity_core::rotate_past`; the kept event is the memory of it. The words derive master *n*+1, its salt and the commitment to *n*+2; the words must derive the current master, else `NotTheseWords`; a `rotate` signed by master *n*+1 alone, unlinking the given keys (a rotation never revokes: links those keys anchored before it stay valid); a `409` or a lost answer reads the log again: an event of ours found there by its hash stands, otherwise it is built again on the new head (*n* from that head, unlinking only keys still valid there), at most `MAX_TRIES` builds, then `LogBusy`; before a build is signed, `identity.keyOwner` of master *n*+1: listed for this identity means the log read is short, `LogBehind`, nothing signed; then the log is read with `master_log_for`, so one below the vault's mark is `ServedLog` or `ForkedLog`, nothing signed, and each build goes out through `publish_by_master`: kept before the publish, the mark raised after it (every flow that rotates goes through `publish_rotation`); the vault stages *n*+1 before each publish (`publish_rotation`; a vault that refuses publishes nothing, a publish refused for good discards the key this flow staged (with its `StageToken`; another app's later stage survives), after any unanswered one it stays staged for `refresh_master` since that answer may still land; it also stays staged on `SignedMeanwhile`, since another rotation of the vault from the same words uses the same key), then promotes it once the rotation landed (`rotate::keep`: a `NotFound` while the vault keeps *n*+1 or later is another app's refresh or a later rotation keeping it first, and counts as kept; with nothing staged and no key at *n*+1 or later, it is stored from the words only while the custody epoch is still the one read before the publish, else it may have been removed and `kept` is `NotFound`; `Rotated::kept` answers the index the vault keeps — *n*+1 or a later one — `Err` on a failed promote: the rotation stands, this device's entry says `holdsMaster: false`); *n*+1 is pushed to each other device valid at the head that the record lists with `holdsMaster` yes or offered, whose own holder fact says it keeps a master key (`record::held_master`: a mark or a fact another key wrote gets nothing, so a device speaks only for itself; a fact without the named master's `masterSig` gets nothing, so a device that gave the key up cannot sign itself back in) and the post-rotation log lets keep it (`link::may_keep_master`, never the record's kind), with the retry list; the record: the master-signed write comes first — it re-attests the recovery key by *n*+1 and lists this device with its holder fact, which *n*+1 proves when this flow's store or promote installed it (for a caller that is not custody, without one; where the vault refuses the proof yet keeps the key with no proven fact, `holdsMaster: false` and no fact; any other failure to sign fails that write, so nothing is pushed) — then the log is read again and the holders are chosen on that read (a device ended during the write gets nothing and no mark; `push` refuses a log below the mark), then the pushes, then pushed apps `offered`, a failed push `NotSent`). The custody epoch is read before the kept index; a vault that answers neither writes and pushes nothing, as `Rotated::record`'s error. Answers `Rotated` |
| `src/flows/restore.rs` | `RestoreFlow`: `start` (parse the words, a wrong word named as `WordsError::UnknownWord`; master #0 → `identity.keyOwner` → the identity whose `m0` it is; the words must derive its current master; the record read with the recovery secret; `devices()`: the device keys valid at the head, each with what the log says (key id, the seq that added it, whether it may keep the master key) beside the record's name and kind, and every one ticked for the lock-out: the record is any device's to write, so its kind unticks nothing), `finish(lock_out, since, this_device)` (`since` checked, an executor of another identity refused `HasIdentity` and one whose device key the log lists but no longer holds valid refused too, all before anything is published, then one rotation (each build's log is checked again for the executor's key before it is staged) that unlinks the chosen keys still valid at the head (so the log shows them ended at the rotation, never sent *n*+1; one already unlinked is only revoked), *n*+1 staged before the publish as in `rotate`, a served log that ends before a master the key index lists refused unsigned as `LogBehind` (`finish` may be called again), then an explicit `revoke` of the chosen keys by *n*+1 with the optional `since`, then `enrol`; the chosen keys are reported `revoked` only once the revoke is published, a failed one is `RotatedNotRevoked` and `revoke_locked_out(since, this_device)` publishes only the revoke (`publish_pending`, the `since` may be corrected: the store refuses one before a key's add; a log that does not read is `RotatedNotRevoked` again), no second rotation; while it is pending `enrol` and a second `finish` are refused, and `finish`'s hand-over excludes the locked-out keys; refused once the flow rotated), `enrol` (refused while the revoke is pending; promotes the staged *n*+1 or stores it from the words held by the flow (under `rotate::keep`'s removal rule, against the custody epoch `finish` read before its publish: `enrol` and `revoke_locked_out` read none of their own, so a removal during the publish is not undone by a retry), this executor linked by an offer bound to its device key that it claims itself, signed by *n*+1 from the words without a vault unlock, *n*+1 to the kept apps, the record written with the recovery key listing this device as the holder; a device already in the log is not linked again; an offer whose claim was accepted and whose confirm the host did not answer, or lost the signing (`SignedMeanwhile`), is kept in the flow (also when the `enrol` future is dropped) and confirmed again while `now < expires + CONFIRM_GRACE_S`, since a first-run executor accepts no other claim). Answers `Restored`, whose `enrolled` carries the enrolment's outcome: an `Err` means the rotation stands and `enrol` on the same flow finishes it, no words typed again |
| `src/flows/link.rs` | `LinkFlow`: `open` (offer signed by the current master at the head, offer link; with a scanned `DeviceString`, bound to its signing key), `scan` (the holder read a device string: an offer bound to its key, the ticket sealed with its `r` to its `enc` into its pre-join inbox with the ticket's `ttl`, `InboxBody::ttl_s`; refuses a string past `exp` or for another store before any unlock; `open` also refuses a string that is past `exp` once the unlock answered), `wait_for_claim` (master-signed list requests; past the offer's `expires` it answers `OfferEnded("expired")` before any request; `link::verify_claim_view` refuses a claim view by another key than a bound offer's (`LinkError::Bound`) or whose device co-signature does not cover its `encKey` and `canKeepMaster`, before anything is signed; the match code, which covers the device string's `r` when the flow was opened with one; `Claimed::can_keep_master`), `may_keep`, `confirm` (the `add` that spends the claim; the device's `DeviceEntry` into the record (`holdsMaster: false`, never over an entry that says `true`: `Linked::record` is `HoldsMaster` then), then with `keep_master` the master key into the device's inbox and `mark_offered`: the entry goes in before the key, so a device that takes it at once ends `true`; answers `Linked`; takes `&self`, so after a failed publish the flow confirms again while the claim is still `claimed`: the push and the record write run only after the publish succeeded; when the store took the add but its answer or the read after it was lost, or the publish never reached it (the read publishes the kept `add` again), a repeat finds this offer's `add` of this claim's key and co-signature in the refreshed log and runs the push and the record write once without publishing; a repeat after those steps ran, or whose log's add is another key's or offer's, goes to the store and is refused before either) |
| `src/flows/master.rs` | `send_master` (`check_keeper` before the unlock: a device key valid at the head that the log lets keep it, `keeper` over `link::may_keep_master`, never the record's kind; one unlock, `ensure_listed`, the push, `holdsMaster: "offered"`), `mark_offered` (crate; the current master is read from the log the key was pushed on: `"offered"` through `write_if`, never over `true`; a device that says `true` is left out, `HoldsMaster` when none is left; a device the record does not list is left out the same way, `NotListed`), `retry_pushes` (the vault's retry list for one identity), `ensure_listed` (private: before each push of `send_master`, a `send-master` request and the retry list, writes the entry a record lacks (`write_if`, `Listed` when it landed in between); when that write fails, nothing is sent), `take_master` (the device's side: the typed `keys().take_master()` call (the JSON dispatcher refuses `identity.takeMaster`); `WithEncKey` answers it from `identity.inboxSealed` with the custody enc key — on a phone `ViaStore` from the store's inbox, both through `take_from` — checked against its own fold (`master_log_accepting`: a log that does not list it as current raises no mark; nothing is asked of the executor between that read and the store), `store_master` — an `AlreadyNewer` is kept: the answer names the index the vault keeps, and the take drops its intent, so the record mark follows the custody-note gate — `holdsMaster` as the vault's custody through `hold_mark_as` (no write when the record, this device's holder fact and this vault's id say so already, and, — once the record says so and the vault confirms in that mark that it keeps the key taken or a later one (else `CustodyMoved`, the message stays), `inboxAck`; `Taken` answers `record` and `ack` apart. `hold_mark` is public, as `hold_mark(executor, vault, did, reader, random)`, for a custody service that calls it again when its keep landed but the mark write failed; it marks the executor's own device under the same custody-note gate, clears a receipt the mark met, and is refused `Protocol` with nothing written when the executor's status does not speak for `did` or names no key id — the entry of a take ends `true` with the index `master_index` authenticates, `false` when the vault keeps none, each write carrying the device's holder fact that says the same (`identity.signHolderFact`, and the vault's proof when it keeps one), the custody epoch re-read after the write and the entry mirrored again while it moved, so a `true` never stands for a copy a `remove_master` took; order: the `MarkOwed` intent, store, the receipt (only for this take's own `Stored`), the mark, the receipt cleared, and only once the record write passed `inboxAck`; `Taken` answers `record` and `ack` apart. When the write fails, the key stays stored and the message is not acknowledged; a write refused `RecoveryNeedsReattest` is also answered as the marking owed, `record_pending`; if the caller's `complete_pending_mark` is cancelled, fails or never runs (a restart), the receipt survives, and the next `refresh_master` takes the waiting message again or, when none waits, makes the mark from the receipt, `Repaired`; a receipt that cannot be cleared is `record`'s error, the key stays stored and the message is not acknowledged), `reattest_recovery` (the device holding the current master re-attests the record's recovery key with it — `Reader::Master`, one unlock — and writes no holder mark: a re-attestation asserts no custody, since an unlocked signer outlives its kept slot), `complete_pending_mark` (the repair a pending take or another refused `holdsMaster` write owes: one unlock, the master-signed fenced `hold_mark`, which also re-attests a stale pair; where the vault keeps no proven holder fact for its key, as after a promote whose own mark failed, it first proves one with that master, fenced by the custody epoch read before the unlock; the repair of `refresh_master` does the same), `refresh_master` (a staged key, by its master index against the log's current one: equal, promoted — only after a log read with `check_used` that still lists that master as current — and this device listed holding it (`Promoted`; when this call installed the key the write is master-signed, which proves the holder fact; else it goes as the device through `hold_mark`, or as the master re-attesting when the stored pair is stale; promoted first or a newer key kept by another app counts — `index` is the index the vault keeps, which the record write names); ahead, left staged, since a rotation's publish may be on its way in any app sharing the vault; behind, or the identity ended, discarded. An owed mark (`MarkOwed`) is first taken again from the inbox, and a take that answers `record_pending`, here or for a rotated-out or missing key, is completed through `complete_pending_mark`, then acknowledged; when that call goes unanswered, or the vault is unavailable, cancelled, without a screen lock or expired, and the note has not landed, the answer is `Repaired` with the error, so the next refresh tries again. Promotion goes by index only: the words derive each index's key, and the staged key is not checked against the log's commitment; a vault on a rotated-out master takes the current one from the inbox, else posts `send-master` and then forgets its key (a failed post keeps it for the next refresh); in an ended identity it reads no inbox, forgets the kept key (`Ended`) and posts nothing; before it promotes or discards a staged key or forgets a kept one it reads that log with `check_used`, so a log that lacks what the master key was used at or signed (a signed terminal sibling folds cleanly) changes no key — `forget_master_at` the custody epoch read with the index, so a key another app installed since, the same one included, survives — only when the vault's `master_index` is known and behind the current one; an unknown index forgets nothing (`Unknown`); a vault that keeps the current master reads the record once and answers `Current` only when it owes nothing — a stale recovery pair (re-attested and marked as the master, `complete_pending_mark`, one unlock) or this device's entry left `offered` or `true` with another index (marked as the device, no unlock) is written now, `Repaired { index, record }`, `record` the error when the read or write failed (owed still, the next refresh tries again); an entry `false` is never overridden by a device write, since an app sharing the vault may keep a key another app installed after this one removed it; answers `Refreshed`), `unlist_lost_master` (the loss-only part of `refresh_master`, for a read that must not acquire or prompt, such as a device list: for a live identity whose vault keeps no key and has no staged one it makes the `sweep_emptied` write for the executor's own device and answers `true`, else `false`; it reads no inbox and takes, promotes, stages, discards, forgets, unlocks and asks for nothing), `remove_master` (refused with `OnlyCopy` unless another vault keeps the current master: the record lists a device valid at the head as `holdsMaster: true` with `masterIndex` = the log's current master index and a `vault` id other than `Vault::vault_id` of this vault, its own holder fact says the same, the vault id included, and the log lets keep it (`link::may_keep_master`, never the record's kind); copies are vaults, so another app's device key on this shared vault, or a `true` without a vault id, is no copy; the pre-forget write marks this device and every other entry naming this vault `false` (`Change::VaultEmptied`), only this device when the custody epoch moved since the release; before that write the release also goes on the vault's own note (`VAULT_NOTE`), so no mark through another device key on this vault writes `true` while the removal is pending (`vault_emptying` in `hold_mark_gated`), and it is popped right after the forget or on any failure; after that write and before the forget, each master-key message that waits in this device's inbox is acknowledged (`ViaExecutor::waiting_masters`, `inboxAck`); a failed inbox read, acknowledgement or forget releases nothing: it also pops the device's release, marks the cleared entries again, and answers that error with the key still in the vault; after a `Forgot`, `sweep_emptied` writes `false` on entries still naming this vault while it keeps no key; after a `Kept`, `mark_cleared_again` marks the other entries that the write cleared `true` again with the kept index (not one whose own note stands released, not while a removal of the vault is pending, not one now unlisted, not one already `true` with no receipt owed: an owed entry is written even over a `true`); the check runs inside the record write on the version it builds on (`record::write_if`), again after each stale version, so of two holders removing at once one is refused; order: the `Released` custody note, then the record says `holdsMaster: false`, with this device's holder fact that it keeps none (a failed write removes only its own release layer), then the waiting master-key messages are acknowledged, then the vault forgets the key — `forget_master_at` the custody epoch that the release read after the reservation, so a key another app installed after that read, the same one included, survives (one installed before it is forgotten); a vault whose `master_index` is `None` is `Protocol`, nothing forgotten, but the staged key at or behind the log and the retry list of the identity are cleared as after a forget, so a retry finishes a removal whose forget landed; `CustodyMoved` clears neither); `push` (crate): `keeper` on the log's events, on the retry list from the start, forgotten only on the store's answer to the put (success, or a 4xx but 429); a failure before the put (a log refused by `check_used`, checked again right before the seal, a vault, an expired unlock, a signer the log does not list as current) keeps it; the put carries `ttl` `MASTER_TTL_S` |
| `src/flows/vouch.rs` | `offer`, `propose`, `receive`, `credentials`, `check`: two people make a relationship credential (VRC) through the executor's `identity.vrc*` calls, and a third checks it. The executor keeps no credential: `receive` checks it and writes it to the private record (`Change::Credential`, `PrivateRecord::credentials`, no two of one `id`), and `credentials` reads them from the record. `receive` and `check` read both logs (`chain_of`) and run `ad4m_identity_core::vrc::check_vrc` here, so the app does not take the executor's word. The sealed texts go between the people by QR code or NFC: the store's joined inbox takes no message of another identity |
| `src/flows/revoke.rs` | `revoke` (a `revoke` signed by the current master, with an optional `since` in ms: the time from which the keys are no longer trusted, within the store's bounds; then the record without the revoked devices; answers `Revoked`; the write reads the newest version with its receipt, so a version the revoked key wrote before the publish still opens and the write keeps what it says, unless `since` is at or before its store time (K17): then nothing in it is used and the write goes over it; the `revoke` goes out through `publish_by_master`), `revoke_and_rotate` ("Also rotate my master key": `since` checked first, not in the future; then a `rotate` comes FIRST, unlinking the targets still valid at the head (`Rotated.unlinked` lists them; one already unlinked ended earlier and is only revoked), then the `revoke` signed by the NEW master *n*+1 from the words with the original `since`, because a frozen log accepts only a `rotate` next; the targets are excluded from the holders sent *n*+1 (`rotate::rotate_excluding`, `kept_holders(.., exclude)`); every call rotates (no "already rotated" guess: a plain earlier rotation may have sent the master to the target); a rotation that landed with the revoke failed is `RotatedNotRevoked { pending: PendingRevoke { did, index, key_ids }, cause }`, and `finish_revoke(words, &pending, since)` publishes only the revoke, for `pending.did` alone (a log that does not read is `RotatedNotRevoked` again), after checking the words derive master `pending.index` and it is still current, on every attempt (else `RotatedNotRevoked`, "the log moved on"); the one resume shared with `answer_with_words` (`finish_answer`) and restore (`publish_pending`); `publish_revoke` (the log read with `master_log_ending`, the publish `publish_by_master`, a `409` or a lost answer built again, at most `MAX_TRIES` times, then `LogBusy`), `check_since`, `still_valid` shared with restore), `key_id_of` |
| `src/flows/unlink.rs` | `unlink_self` (a device signs its own `unlink`, no vault; the result, `SelfUnlinked`, names the key the caller must destroy at once: a surviving copy can still sign a link with an old anchor, which only a `revoke` ends; a key the executor holds unlinks itself through `identity.unlinkSelf`, which destroys it), `unlink_key` (the master unlinks another key; one unlock, `MasterUse::Unlink`; then the record without the unlinked device, as after a revoke; answers `Unlinked`) |
| `src/flows/guardians.rs`, `approve.rs`, `recover.rs`, `cancel.rs` | social recovery (key log format 2; feature `format-2`; `FlowCtx` holds the executor, vault, clock and random). `GuardiansFlow` (`start` builds the policy and a `guard`, refuses a guardian with whom the owner holds no relationship credential (`approve::credential_with`), makes the guardians key and splits it (Shamir, `ad4m_identity_core::guardian_shares`), sealing each share to the devices of its guardian; `finish` takes the words, writes the policy to the private record, in `safeguards["guardians"]`, and the record master-signed with the guardians key, and posts the `guard`; `policy_of` reads the policy back: the log holds only its hash; `accept_share` is the guardian's side and keeps the share in its own record (`guardianShares`)). `RecoveryAsk` is what the recovering device shows one guardian in one handover: the owner, the head, the new master key, a fresh nonce and the public half of the recovery's `ShareKey`. `ask_of` makes one for a guardian (the same `ShareKey` for each guardian of the recovery; its secret half stays in memory like the new words). `approve` (takes the ask; reads the guardian's oldest credential with the owner that checks, or `approve_with` takes one the caller names; its executor signs one `ApprovalRequest` with the ask's nonce and that credential; it answers `Approved`: the approval and the guardian's share of the owner's guardians key, sealed to the share key of the ask, when it holds one for the policy the owner's log commits to). `recover` (the new words' master key, the nonces that it issued, the approvals, the post; it refuses an approval with a nonce that it did not issue). `recover_record` runs after the `recover` landed and before any restore: it combines the threshold of shares, opens the old record (`Reader::Guardians`) and writes it again for the new words with no guardians key (`GuardiansWrite::Drop`), credentials included. `cancel` (the current master key signs the store's cancel request). Each pending call answers a `PendingChange`. `RestoreFlow::start_of` enrols a device with the new words once the `recover` joined the log. `ViaStore` posts and cancels pending events but cannot read a log that holds a `recover` (its `admitted` fold is the plain one; it fails with `ApprovalsUnchecked`), so a phone that uses `ViaStore` cannot yet follow a recovered log or run `recover_record` |
| `src/flows/requests.rs` | `check_poster` (the request's signed store request: its device key, valid at the head and at the position it names, over `JCS({body, expires})`), `answer` (refuses an expired request and a `confirm-revoke` naming a key not valid at the head; `send-master` as `send_master`; `confirm-revoke` without `rotate`; then the master-signed delete, whose failure is `Answered`'s `deleted`, not an error; `rotate` is `NeedsWords`), `answer_with_words` (a `confirm-revoke` with `rotate` as `revoke_and_rotate`: rotation first, then the revoke by *n*+1, with the person's `since`; deleted with master *n*+1; `Answered::Rotated { rotated, deleted }`: a failed delete is reported beside the rotation, not as an error; after `RotatedNotRevoked`, `finish_answer` publishes only the revoke and deletes the request), the device's side: `ask_for_master`, `ask_confirm_revoke` (refuses an empty list, a key not valid at the head, or an executor that speaks for another identity) |
| `examples/holder.rs` | the flows over JSON lines against a real executor (features `ws,test-vault`), for `tests/js/tests/identity.test.ts`; `connect` with `custody: true` goes through `WithEncKey` with a fresh `SoftEncKey` (needed for `prepareDevice` and `take_master`) |
| `tests/flows.rs` | the flows against a real `identity-store` (router in process) through a test executor, each behind `WithEncKey` as a custody service; the executor's calls are logged, so a test can check no plaintext master key crossed it |
| `tests/store.rs` | the same real flows through `ViaExecutor<ViaStore>` (both sides are phones): claim, accept + join, the pre-join ticket claim, `take_master` (`ViaStore` runs `take_from`, as `WithEncKey` does), `send-master` post/answer, the record's read/write and stale-version merge, a link-as-holder and a revoke, a restore with the recovery key, and the `not-served` refusals |

## Rules

- **The 12 words are the root authority.** They derive every master key, the salts and the
  recovery secret, so they rotate, revoke and enrol without any device of the log; a rotation
  revokes no one's copy of them. Master keys live in a `Vault`; a flow reads one only through
  `Unlocked`. **The words and master keys never reach an executor or a log.** No `ViaExecutor`
  call takes or returns one.
- **The vault's writes are atomic and generation-aware** (`Vault`): `store_master` and
  `promote_master` never replace a kept key with a lower index (they answer
  `Stored::AlreadyNewer{kept}` instead; a promote then discards the dead staged key), and
  `forget_master_at(scid, epoch)` is a compare-and-delete (`Forgot::{Forgot, Kept(kept)}`).
  The vault is shared by every app on the computer, so no flow reads the kept index and then
  writes or deletes unconditionally — every read-then-write goes through the vault's rule,
  and every answer and record write names the index the vault keeps.
- **The custody note** (`CustodyNote`, `Vault::custody_note` / `swap_custody_note`, a
  compare-and-swap keyed by identity and device key id, so apps on one vault through one
  executor share it). **The note is a stack**: each operation puts one layer on top, and the
  layer keeps the note below it (`restores`). Each layer carries a random `NoteToken`. An
  operation changes or removes only its own layer (`settle`, `commit_own`, `pop_own`,
  `clear_own` in `flows/master.rs`), so it never puts back or removes a layer that another
  operation wrote. The layers:
  - intent, `MarkOwed {index, epoch, token, acquired: false}`: a take, promote, create, rotate or
    restore reads the custody epoch, pushes the intent, and only then stores or promotes. An
    intent proves nothing and never lets a mark say `true`.
  - receipt, `acquired: true`: set by `settle` only when the operation's own
    `store_master`/`promote_master` answered `Stored::Stored`. `AlreadyNewer`, and a promote
    another app made first (`rotate::promote` answers `(kept, false)`), remove the intent. Then
    the mark; `clear_own` takes the receipt and the layers below it that the mark checked
    (`Marked::checked`) once the mark met it (`Marked::met`), and a take acknowledges its
    message only after that. A layer written after the mark checked the note (a receipt a
    removal owes, under the open intent) stays.
    A `create`'s receipt also carries the words' recovery key, attested by master #0
    (`recovery`). The `create` pushes its intent before its store and settles it right after,
    before it keeps or publishes the incept (`create::install`): a vault that cannot keep the
    note publishes nothing. After a store or promote that errored, a `create`, `rotate` or
    `restore` takes its intent out only where the vault does not keep its index (`abandon`): the
    error can follow a store that landed, and that intent is what a later refresh carries. A
    take leaves it. A refresh's promote that answers `NotFound` takes its intent out (the vault
    keeps no key at or past that index: `rotate::promote`); any other promote error leaves it.
    An intent proves no store and makes no mark. A vault that cannot read
    the epoch gives the intent epoch 0, so its receipt takes out no release written over it.
    When the first record write, or a step before it, fails, or `resume` finished the publish,
    the repair or `complete_pending_mark` installs it with a master-signed write, so the words open the record it makes. The key is
    install-if-missing (`record::RecoveryWrite::IfMissing`, decided on the version each write
    attempt builds on): one installed since stays. Another device can make the first record
    before this repair, and that record does not list the creator. The same write then adds the
    creator's entry and leaves the other entries. `repair_mark` does this only for a note whose
    recovery key the record lacks. It leaves any other unlisted device as it is. `clear_own` keeps a receipt with `recovery`,
    also under a newer receipt it clears, while the version written has no recovery pair
    (`Marked::recoverable`), e.g. after a device-signed mark.
  - release, `Released {epoch, token}`: `remove_master` pushes it, re-reads the epoch (when it
    moved, a store came between: pop and retry), writes `false` only while the release is
    the top layer, then forgets at the epoch. A failure pops only its own release. A removal
    that finished retires the releases below its own (`retire_below`): each is removed or
    superseded by a receipt whenever the newer release goes, so no flow can see them again,
    and repeat removals on an empty vault keep one release, not one per removal. Open intents
    and receipts stay (an intent can be a take still in flight), so an intent that a crash
    left adds one layer, until the clear of a later receipt takes out the layers below it.
  - the vault's release: the same `Released` layer (same token), pushed by `remove_master` on
    the vault's own note (`custody_note(scid, VAULT_NOTE)`, the reserved key `"vault"`; log
    key ids are `m<n>`/`d<n>`) after its device release and before its `VaultEmptied` write.
    `vault_emptying` says it holds while its epoch is the current custody epoch; a store,
    promote or forget on the vault moves the epoch past it. The removal pops it (token-exact)
    right after the forget, whatever it answered, and before its device release on a failure
    before the forget. A failed record write (it may have landed with its answer lost), a failed
    acknowledgement of a waiting master-key message, or a forget
    that errors, released nothing: the removal also pops its device
    release and marks this device and the entries it cleared again from the vault
    (`mark_kept_again`). Its own entry it marks again only when its write found it listed here
    with its own holder fact saying so (`keeps_here`, as for the other apps below), and leaves
    it to the next refresh, with a receipt, when the vault's proof is older than the removal's
    "keeps none". A removal cut off before that leaves the releases: marks on the vault under-claim until the epoch moves, or the same
    device's next removal retires it with the device releases it retires. A refresh does not
    take it out: it cannot tell a cut-off removal from one still in flight in another flow of
    the same app.
  - what a removal owes the other apps (`owe_restore`): before its `VaultEmptied` write it puts
    a receipt on the note of each other device key whose entry the write clears and whose own
    holder fact says it keeps, in this vault, the kept index or an earlier one (`keeps_here`;
    the entry's `holdsMaster` and `vault` are any record writer's word and earn none). It goes
    under that note's open intents, above the receipt in effect, never over a release. Its token
    starts with `RESTORE`. `mark_cleared_again` marks every cleared entry again, moves each
    receipt to the kept index and pops it once its own write marked the entry, also one that says
    `true` already (any record writer's word); when that write fails or
    the app stops before the forget, it stays and that app's `refresh_master` makes the mark
    while the vault keeps the key. `repair_mark` leaves
    a landed note while `vault_emptying`. A store between the removal's epoch check and its
    write ends `vault_emptying` while the write is still on its way. The mark is written even
    when the record says `true` already (below, for every receipt), which makes the removal's
    write stale, and its retry sees the epoch moved. A removal that forgot the key takes every
    `RESTORE` layer of its epoch or earlier off the listed devices' notes (`retire_forgotten`);
    receipts of acquisitions stay. Not covered: a rotation before that refresh (the receipt is
    for one index, and goes as stale); a cut-off removal until the epoch moves; a stop between
    the forget and `retire_forgotten`, which leaves the layers until a later removal finishes.

  `CustodyNote::standing`: from the top, pass over open intents; the first release or receipt
  decides. `commit_own` removes releases above its intent with an epoch ≤ the intent's (its
  store beat them); a receipt also defeats every release below it. The gate
  (`hold_mark_gated`) writes `true` only for `Standing::Acquired(i)` with the vault keeping
  `i`, `false` for `Released` or no key kept, and otherwise leaves the holding unchanged (a key
  in a shared vault without this device's receipt can be another device's). While the vault's
  release holds (`vault_emptying`), it never writes `true`: a sibling's receipt does not
  re-advertise a vault that another device key's removal is about to empty (the
  removal on another vault would count it and forget the last other copy). It
  reads the epoch, then the note and the vault's note, and its precondition re-reads both
  inside the record's version check (`record::write_checked`). The record's versions order the writes, so a removal racing
  a mark either wrote its release before the mark's check (the mark writes `false`) or after
  it (its own `false` write comes later on the record). `refresh_master` repairs a mark only
  from a landed note (`CustodyNote::landed`: a receipt for the kept index). A note with open
  intents only proves nothing and is cleared (an under-claim after a crash between the store
  and the receipt), with one exception: an intent for the kept index beside the device's own
  holder fact that it keeps none becomes a receipt and is marked, unless the note stands
  released or a removal of the vault is pending (which leaves the intent). That is the repair
  for a `sweep_emptied` write still on its way over a promote cut off before its receipt.
  **Such an intent is dropped only after a proven mark of this repair, or where the record does
  not list the device `true` on this vault.** Until then a listed entry is carried forward as
  with no note (`Gate::Carry`), also when it shows the mark already: the newer version stops the
  `false`. The carry has the condition of the no-note case (`keeps_here`, below): an entry that
  lists this vault without the device's own fact for it gets no new version, so a pending
  `false` can still land; the intent stays. A carry whose proof the vault refuses writes
  nothing, never `false`. A mark clears a layer only through `clear_own` on `Marked::met`, which
  is set only for a `true` that carries the proof of the kept index. A carry also needs the
  entry's own signed copy for that index in this vault (`record::signed_copy`): a holder that
  cannot get a fact signed carries the `true` and keeps the intent. So when the carry fails,
  lands unbacked, or the `false` lands under it, the intent is still there for
  the next decision. A refused repair (`CustodyNoteMoved`) decides again in the same call. A
  `false` signed before the repair's proof has the same fact counter as the proof, so the
  repair proves again (`proof_spent`), with a second unlock where it had unlocked already.
  With no note, a listed holder re-attests a stale pair or carries its mark to
  the kept index only when its own holder fact says that it keeps a key in this vault
  (`keeps_here`): the entry's `holdsMaster`, `vault` and `masterIndex` are any record writer's
  word and prove no custody. `record::signed_copy` is the one reading of what a device signed;
  the removal's receipts (`keeps_here`), `another_copy` and
  `record::lacks_fact` use it too, the last two for an exact index.
  A vault that keeps no key says nothing by itself: `refresh_master` writes `false` on its own
  device's `true` entry (`sweep_emptied` with `own`), whichever vault it names, only when
  `Vault::keeps_master` answers `false` and
  `vault_emptying` is false. **The custody note does not stop the sweep, and the sweep leaves it
  as it is**: an intent or receipt can stay for good (a take that stopped, a mark that failed,
  then the key lost), and `store_master` takes no epoch, so none can be told from one still
  running. Safety against a running acquisition is the record version rule below. A caller that is not the custody service writes that `false` without
  a holder fact (`sign_facts` keeps the older one). So the sweep also takes a `false` entry whose
  own fact still says that it keeps a key, once a probe of `sign_holder_fact` answers one; a
  caller it answers `None` writes nothing more. Both cases are `record::claims_master`. A caller
  runs `refresh_master` on an empty vault too, or a lost key stays listed; one that read the
  record already may skip it while `claims_master` is false for its own entry. A read that must
  not acquire a key or prompt calls `unlist_lost_master` instead, never `refresh_master`: the
  refresh takes a master key that arrives in the inbox at any moment, so an inbox check before
  the call does not keep it from storing one.
  **No receipt is cleared without a record write of its own**, even when the record lists the
  device so already (`take_master` always marks; `repair_mark` writes such an entry again as the
  device, with no unlock). The sweep checks on the version it builds on and the store takes only
  that version plus one: a sweep that checked before the key was back meets the newer version,
  checks again and writes nothing, or lands first and the mark replaces it. A shortcut that acks
  or clears on a read alone lets a pending `false` land over a key acquired again.
  A vault outside this crate (`ad4m-custody`'s `DesktopVault`, `ad4m-phone-custody`) must implement both methods with a
  compare-and-swap on the whole note (all nested layers) and persist it as opaque serde JSON.
- **One unlock per flow** (`Vault::unlock`): linking signs the offer, the list requests, the
  `add` and the ticket push (`LinkFlow::scan`) under one unlock. A callback
  (`with_unlocked(callback)`) would fit a synchronous flow; the
  flows are async across network calls, so the unlock is a guard the flow holds instead.
- The client re-checks what it reads: every log goes through `fold` here too,
  and a folded log whose DID is not the one asked for is refused (`request::log_of`,
  `WithEncKey`'s `take_master`, and `ViaStore`'s admitted log), before anything is signed,
  kept or acknowledged.
- **The master key is not used on an older log.** The executor may be a host's and serve a
  valid prefix in which a revoked key still stands, also one it made long enough again with an
  event of its own (it holds a device key, which may `unlink` itself at the revoke's seq). The
  vault keeps, per identity, a **mark**: the seq and event hash of the highest head served or
  published for a use of the master key (`Vault::head_used`, raised only, by
  `mark_head_used`). One step under one lock reads the mark, asks whether the new head's log
  holds it and stores the head: it answers `false` to another hash at the mark's seq, and to a
  higher head whose log does not hold the mark. Then another flow of the vault marked another
  branch since the check, and this flow stops with `ForkedLog`, a `revoke` or `unlink` too. A
  head below the mark answers `true` and leaves it. Every flow that uses the master key reads
  the log with `request::master_log_of`, which checks and raises that mark, before the unlock; no master signature follows an await without a new check: the flow checks
  its log again with `check_used` before it signs (`LinkFlow::open`, `wait_for_claim`, `push`,
  the deletion of an answered `send-master` request), or reads it again as the last await
  before the signature (the deletion of an answered `confirm-revoke` request, with or without
  the words). The private record's master-signed reads and writes check again right before the
  envelope (with its attestation) is signed and right before each store request is. A head below
  the mark is
  `ClientError::ServedLog`; a log with another event at the mark's seq is
  `ClientError::ForkedLog`. A take counts as a use (`take_master`): it
  reads the log with `master_log_of` before it stores the key, so a device that never signs with
  it still refuses a log that does not hold the head it took the key at. A log that does not list
  the taken key as its current master is refused before that, and marks nothing. A vault that
  never took or used the key has no mark, and a revoke made on
  another surface is unknown until a log shows it.
- **A log in a later format is `ClientError::NewerFormat`** (`ClientError::from(RpcError)`: a `409`
  whose message starts `newer-format:`; `ViaStore` builds the same `409`). The flows read the log
  before they sign, so this ends them with nothing signed. After a rotation it is
  `RotatedNotRevoked`, with the pending revoke kept and `NewerFormat` as its cause. Surfaces show
  `ad4m_identity_steps::NEWER_FORMAT`.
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
  A kept `rotate` (the words sign it, `Publishing::Rotation`) is forgotten when the served
  log already rotated to its master. It is published again only while the
  vault still keeps or stages that master (custody); the rotation flow never sends one of its
  own builds again, it builds anew. One refused or unsent whose seq is still free gives way to
  the next rotation only (a kept `revoke` of keys that rotation's caller revokes next gives
  way to it too); until then every use of the key is refused, a `revoke` or `unlink` of other
  keys included.
- **A taken seq of a kept `rotate` narrows only** (`request::passes_a_taken_rotate`). When the
  served log holds another event at the rotate's seq, it may be a fork of the log the rotation
  landed in (its answer lost, then a host's own event over the older log). A plain `revoke` or
  `unlink` goes past it and is published on the served log; it neither forgets the rotate nor
  keeps its own event over it nor moves the mark. Every other use of the key is `ForkedLog`
  until a rotation from the words replaces the kept one.
- **Words-signed flows raise the mark too.** `publish_rotation`, `publish_revoke` (so
  `finish_revoke`, `revoke_and_rotate`, `answer_with_words` and the restore's revoke) take
  their master from the words, yet read the log through the same check and publish through
  `publish_by_master`, so a later use of the vault's key refuses a log without their events.
- **A kept event is forgotten last** (`master_log_for`, also one with nothing left to do, or
  one the log shows): only after the log passed `check_used` and
  `mark_head_used` raised the mark to its head. A failed check or mark keeps it, so it still
  refuses an older log. After its own publish `mark_published` forgets the event only when the
  mark is that event. `Vault::publish_done` names the event (its seq and hash,
  `ad4m_identity_core::event_hash`) and removes nothing else: a publish answer that arrives
  late leaves a newer kept event.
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
- The `store` feature builds for `aarch64-linux-android` and `x86_64-linux-android` without
  tokio's runtime: `cargo check --release -p ad4m-identity-client --target <target>
  --no-default-features --features store` must pass. A synchronous surface drives the async
  flows on a current-thread executor (`futures::executor::block_on`, or tokio's
  `Builder::new_current_thread`): nothing in `ViaStore` needs `Send` or multi-thread.
- **Custody before publish.** `create` stores master #0, its receipt (from the intent it pushed
  before the store) and the co-signed incept in the vault before `identity.publish`, and forgets the incept only when the publish answers. A vault that
  refuses leaves nothing public; a lost answer is finished by `resume` (or `finish` with the
  same words), which publishes the identical incept again (the executor answers a repeat of a
  held log with the store's head).
  A rotation (`rotate`, `revoke_and_rotate`, `answer_with_words`, `RestoreFlow`) stages
  master *n*+1 in the vault before `identity.publish` and promotes it once the rotation
  landed: a vault that refuses publishes nothing; a publish refused for good discards the
  key that flow staged (its `StageToken`, so two apps rotating at once never discard each
  other's) and revokes nothing; a flow cut off after the publish, or whose answer was lost,
  leaves the key staged. The vault is shared by every app on the computer, so any app's
  `refresh_master` may meet a staged key mid-publish: staged index equal to the log's current
  master index, promoted (on a log that passed `check_used`); ahead of it, left alone (the publish may still land); behind it,
  discarded. A flow's own promote that finds the key already promoted (`NotFound`, the vault
  keeping that index or a later one) reports the index the vault keeps. With neither a stage
  nor such a key, `rotate::keep` stores it from the words only while the custody epoch did not
  move since before the publish.
- `create` publishes no proof of work: the store has no brake yet and admits a `#0` without
  one; the `pow` step comes with the brake.
- **A master key leaves the vault only sealed.** `MasterSigner::seal_self` builds, signs and
  seals the `master` body inside the signer; the payload's copy of the secret is wiped there.
  It goes only to a device key valid at the head, without the bot or the sign-in mark, that the log lets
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
  precondition sees `None` there, so it never takes that unwritten entry for a stored one. A
  device key that has no id in the log gets no entry. A `RecoveryWrite::IfMissing` write adds
  the same entry to a stored record that does not list the device.
- **A distrusted writer does not stick the record.** When a `since` refuses the newest
  version's writer (K17), `record::read` answers `RecordError::Distrusted`, and every write
  (`write`, `write_as` with any `Reader`) writes the next version over it (any other refusal is
  an error and writes nothing): started as above, with the recovery key that counts, since the
  store keeps only the newest version and the client keeps no content. The other entries and
  pending revocations are lost. A rotation finds no holders in such a record. When its recovery pair is also stale after a rotation, its key
  has only the distrusted writer's word, so it is never attested: only a master-signed write
  that brings the words' recovery key (a restore, a rotation) passes, and every other one is
  `RecoveryNeedsReattest`.
- **An older holder fact refuses the whole record.** A record whose entry carries a verified
  holder fact below the vault's mark for that device is `RecordError::StaleHolderFact`: no
  read answers it, a rotation pushes nothing from it, and no write goes over it. A writer that
  put it there stops this app until a `since` refuses that writer (a distrusted record is
  written over without its facts).
- **The fact counter has an end.** `n` is signed in canonical JSON, so it stops at 2^53 − 1
  (`record::next_fact_n`). A write whose next fact would pass it is
  `RecordError::HolderFactExhausted`: the executor is asked to sign nothing, nothing is put and
  the vault's marks do not move.
- **A record write checks its log** (`record::write`, `check_used`) after its last await and
  right before the put: a log below the vault's mark or kept event, or on another branch,
  would seal the record key to a device that has since been revoked, and another flow of the
  vault can raise the mark while the write waits. No await goes between that check and the put. Pending revocations leave the record only once their key
  is revoked (an `unlink` keeps them). One kept event does not stop the write
  (`request::check_used_for_seal`): a `rotate` that ends no key and is the next event after the
  served head. Another app of the vault is then in a rotation, and a record sealed on this log
  reaches the same devices.
- **Custody before the push.** A push is on the vault's retry list before the inbox write and
  forgotten once the store takes it, or refuses it for good (any 4xx but 429), or its device
  key leaves the log; every failure before the put keeps it (a served log below the mark or on
  another branch, a vault that fails or still holds an older master, an expired unlock). The
  caller must call `retry_pushes` at each start and unlock: nothing in this crate does. A key
  goes only after the record lists the device.
- **At least once.** A push whose answer was lost is put again, and a request whose delete
  failed stays in the box and may be answered again: delivery of a master key is at least
  once, so a device may take the same key twice or an older key after a newer one is kept —
  `take_master` and `answer` act idempotently (the vault rule keeps the newer index, each
  message acknowledged once the record says the device holds the key; a `confirm-revoke` of a
  key no longer valid refused before anything is signed).
- **The record before the acknowledgement** (`take_master`). The store deletes an acknowledged
  message, and a take of it is what writes `holdsMaster: true` for a received key. So the take
  writes it first and acknowledges only a record that says so: after a failed write the next
  take writes it, and after a failed acknowledgement or a crash a repeat take stores
  the same key again, writes the mark again and acknowledges. A mark that lands from a vault
  which no longer keeps the key (a removal won) or cannot say which it keeps, or that says
  `false` or finds a removal still emptying the vault, is no success:
  the mark stands, the take answers `CustodyMoved` and nothing is acknowledged. While the recovery key waits for a new attestation the write is refused
  (`record_pending`): the message stays until `complete_taken(executor, vault, &mut taken,
  clock, random)` has marked the key and acknowledged it. An app calls it for a pending take
  without taking again; `refresh_master` calls it too. It writes the holder fact the take
  proved and the vault kept.
- **The holder fact is proven with the master in hand** (`master::prove_custody`): the create,
  a take, a rotation's own device, a restore and a refresh that promotes. Every other record
  write carries the vault's proven fact unchanged and unlocks nothing. A vault keeps one fact,
  so it counts for a device only when it names that device key and is no older than a fact of
  that device already seen in the record (`master::has_proven_fact`); a repair that finds no
  such fact proves one anew. Another app on the vault can replace it before the write: a `true`
  that leaves the entry without that proof meets no receipt (`record::lacks_fact`: the fact must
  name the index and this vault, so one for the same master in another vault is none), so the
  next refresh proves it. `keep_holder_fact`
  answers `false` once custody moved; where the vault then still keeps that key with no proven
  fact, the app claims nothing for it: a take stops (`CustodyMoved`), and the record write of a
  create, rotation, restore or promote lists the device `holdsMaster: false` and signs no
  fact for it.
- **A removal voids the waiting deliveries** (`remove_master`). A message that a take left in
  the inbox would store the removed key again on a later take. So the removal acknowledges
  each master-key message of this device after its record write, which carries the only-copy
  check, and before the vault forgets the key. The removal first reserves
  (`Vault::reserve_removal`), so a holder mark or a proof in flight on the computer stops;
  `remove_master`'s doc lists the interleavings. A stop or a failure between these steps leaves
  the key in the vault, and the caller calls `remove_master` again, as after the
  `CustodyMoved` it answers for a key stored after its release read the custody epoch. Only an app whose adapter holds the enc key
  (`WithEncKey`, a phone's `ViaStore`) can tell a message's kind, so on a computer the custody
  service does the removal of a key that it keeps. A key that a holder sends after the removal
  is a new delivery. `refresh_master`'s forget of a rotated-out key is not a removal and
  acknowledges nothing: `take_from` accepts only the log's current master.
- The match code (30 bits) is for the person to compare two screens, not an authentication:
  a claimer could grind device keys to a code. The offer secret, the single claim and a bound
  offer keep strangers out; never treat a matching code as proof of the key.
- **The custody enc key opens the master-key seal.** The log's `enc` for a device that may
  keep the master key is the custody service's own X25519 key (`WithEncKey` lists it at
  `create`, `prepareDevice` and `claimOffer`); the wallet's enc key stays in device strings
  and pre-join tickets. The executor passes the inbox as sealed text
  (`identity.inboxSealed`) and takes no master key. A phone has no
  executor: its `ViaStore` holds its own enc key and runs the same `enc::take_from` on the
  store's inbox, so the desktop and the phone open, check and choose the master key in one
  place.
- The app reads the record as its executor's device (`unwrap_record_key` opens the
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
  master attested) unchanged; only a master-signed write installs, replaces or drops it. When
  the stored pair's attestation is stale after a rotation (`Opened::recovery_key` set,
  `Opened::recovery` none), a device write is refused `RecoveryNeedsReattest` — sealing the
  record without the key would leave the words unable to open it — and a device holding the
  new master re-attests it (`reattest_recovery`, `refresh_master`'s promote through
  `complete_pending_mark`, or a pending take's `complete_taken`). A re-attestation through `reattest_recovery` writes the recovery pair only and
  no `holdsMaster` mark — an unlocked signer outlives its kept slot, so the holder mark comes
  only from the operation that kept the key, fenced by the custody epoch (`hold_mark`). A
  revoke under a stale pair still publishes the `revoke`; only its record rewrite is refused
  until a re-attest. The store holds the same rule: it
  takes no device write that drops a stored recovery key (`recovery-key`), so while the
  attestation is stale only a master-signed write passes. A phone
  reads and writes the record over `ViaStore` (`identity.record`/`recordPut` signed by its
  device key, or a master-signed request on a restore), with the same checks and the same
  refusal.
- **A rotation needs the words, not a master key.** `rotate` is signed by master *n*+1 alone,
  derived from the words; no flow rotates from a vault key. The flows that rotate (`rotate`,
  `revoke_and_rotate`, `answer_with_words`, `RestoreFlow`) never unlock the vault.
- Restore reads the record before this device is in the log, and writes it before the record
  has an entry for this device: the store requests are signed by the current master, and the
  record is opened with the words' recovery
  secret. The executor only passes those requests on (`identity.record`/`recordPut` with
  `request`).
- Not here yet: the brake (proof of work, rate limits) on a `409` loop: the client stops
  after `MAX_TRIES` builds with `LogBusy`; password steps.

## Tests

```bash
cargo test -p ad4m-identity-client --features ws,test-vault
cargo clippy -p ad4m-identity-client --all-targets --features test-vault -- -D warnings
cargo fmt -p ad4m-identity-client --check
cargo build -p ad4m-identity-client --target wasm32-unknown-unknown
cargo build -p ad4m-identity-client --example holder --features ws,test-vault
```

The flows against a real executor: `cd tests/js && pnpm run test-main-identity` (the VRC exchange is `tests/identity-vrc.test.ts`).
