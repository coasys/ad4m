# ad4m-identity-core — agent guide

The identity core of `did:scid:coasys:1`.
The key event log (KEL) is one chain type on `ad4m-hash-chain`: `Event` implements its
`Entry`, `KelPolicy` holds the spec's rules K1–K15, and `fold` gives a `KelChain`
(`Chain<KelPolicy>`) whose `state()` is the `KeyState`; `did_document` derives the DID Core
document at a seq. The spec with every rule is `docs-src/identity/did-scid-coasys-1.md`; the
vectors are `vectors/*.json`. The spec has three parts: Part A, the format (sections 1–12:
events, replay, key validity, resolution, the DID document), binds every verifier and
resolver; Part B, the host profile (13–14: the HTTPS log route, and admission such as the
proof of work as host policy), binds hosts; Part C, the wallet profile (15–17: the 12 words,
the signing domains other than `coasys:kel`, the device inbox, the private record and the
request box), is informative.

| File                     | What                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| ------------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `src/lib.rs`             | `FORMAT`, `DID_PREFIX`, `KEL_DOMAIN`, `KelChain`, `fold`, `fold_stored` (feature `stored-fold`), `fold_json`, `import`, `import_json`, `event_hash`, `derive_scid`, `commitment`, `error_code`, `did_of`, `scid_of`; re-exports of the module (`Hash`, `Proof`, `Head`, `Chain`, `ChainError`, `ChainPolicy`, `Entry`, `ForkEvidence`, `ImportOutcome`)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| `src/event.rs`           | `Event`, `Op`, `DeviceKey`, `KeyLife`, `Kind`; the strict JSON parser `Event::from_json`, and `Event::from_json_text` for text (also behind `Deserialize`; refuses a duplicate member name)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                |
| `src/policy.rs`          | `KelPolicy` (`genesis`, `apply`), `FoldError`, `FormatError`                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
| `src/recovery.rs` | format 2 (feature `format-2`, spike): `GuardianPolicy`, `policy_hash`, `Approval`, `RecoverStatement` (domain `coasys:recover-approval`), `LogLookup`, `KeyListing`, `ChainLookup`, `verify_recover` (the guardians' logs against the approvals of every recover of a chain), `verify_recovers_from` (the same for the recovers from a seq on: use it where the earlier ones were checked when they were appended), `AppliedRecover`; with `build`: `approval_statement`, `sign_approval`. `fold` checks the structure of a `recover`; `verify_recover` checks the guardians (`docs-src/identity/format-2-guardian-check.md`) |
| `src/state.rs`           | `KeyState`, `KeyRecord`: `key_valid_at`, `is_bot`, `is_sign_in`, `speaks_for_person` (neither mark), `current_master`, `key_id_of`, `device_key_id_of` (content signers: device keys only), `next_device_id`, `encryption_keys_at`                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           |
| `src/keys.rs`            | X25519 multikeys; key-type checks; `X25519Secret`, `x25519_multikey_of`, `x25519_secret_of_ed25519` (an executor key's `enc` secret)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| `src/seal.rs`            | the one HPKE construction (RFC 9180 base mode, X25519/HKDF-SHA256/ChaCha20-Poly1305, `base64url(enc ‖ ct)`), crate-private; used by `inbox` and `record`                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   |
| `src/inbox.rs`           | the device inbox (spec section 17): `InboxAddress`, `pre_address`, `InboxPayload`, `InboxBody` (`OfferTicket`, `Master`), `sign_payload`, `seal`/`open`, `check_payload` → `Accept` (`ClaimOffer`, `KeepMaster`, `Stale`), `PreInboxAuth` (`sign_pre_auth`, `verify_pre_auth`), `check_sealed` (the store's shape check), the limits (`InboxBody::ttl_s`: `MASTER_TTL_S` 24 hours, `JOINED_TTL_S` 30 days)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 |
| `src/record.rs`          | the private details record: `SealedRecord`, `PrivateRecord`, `DeviceEntry` (with `holdsMaster: true`, `masterIndex` and `vault`), `VaultId` (16 random bytes per identity and physical vault, base58btc on the wire; copies are vaults), `DeviceKind` (wire words `desktop-app`, `phone-app`, `browser`, `server`, `community-host`, `coasys-cloud`, `bot`; `browser` is a browser's WebCrypto key, which the Devices list may revoke; pinned in `vectors/devices.json` `deviceKinds`), `Place`, `HoldsMaster`, `PendingRevocation`, `RevocationReason`; a device's own word on its custody, `HolderFact`, `HOLDER_FACT_DOMAIN`, `own_fact`, `held_master`; `readers` (who a record is wrapped to), `seal_record` (signs the envelope), `open_record` (verifies the receipt and the envelope first), `verify_envelope` → `Writer` (at the head), `envelope_signing_bytes`, `check_sealed` (the store's check), the store's `RecordReceipt` (`sign_receipt`, `verify_receipt` → `Writer` at the receipt's seq, `envelope_hash`, `RECEIPT_DOMAIN`), `record_aad`, `wrap_info`; the recovery key's `RecoveryAttestation`, `Recovery`, `attest_recovery_key`, `verify_attestation`, `recovery_of`, `attestation_signing_bytes` |
| `src/requests.rs`        | the request box: `DeviceRequestBody` (`SendMaster`, `ConfirmRevoke`), `PostedRequest`, `check_post`, `posted_bytes`, `verify_posted` (a reader's check of the poster, on `BoxedRequest`/`SignedStoreRequest`), `REQUEST_TTL_S`, `MAX_OPEN_REQUESTS`, `MAX_OPEN_REQUESTS_PER_KEY`                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           |
| `src/document.rs`        | `did_document(chain, version, also_known_as)`: `DidDocument`, `VerificationMethod`, `DocumentMetadata`, `DocumentError` (spec section 9); the contexts `DID_CONTEXT`, `MULTIKEY_CONTEXT`, `COASYS_CONTEXT`                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 |
| `src/domain.rs`          | the signing-domain registry and labels (spec sections 7 and 16); `signing_bytes`, `verify_signed`, `check_domain`; `LINK_DOMAIN`, `AGENT_RECORD_DOMAIN`, `HEAD_DOMAIN`, `REQUEST_DOMAIN`, `SESSION_DOMAIN` (key statements: a device key's login on an executor); `HeadStatement` (what the store signs for a head; the store signs it, executors verify it)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
| `src/pow.rs`             | `Pow`, `solve`, `solve_range`, `check` (the brake's proof of work, bound to the SCID; host policy, spec section 14)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| `src/link.rs`            | device linking: `Offer`, `SignedOffer`, `Claim`, `ClaimBody`, `ClaimView`, `OfferState`, `LinkError`; `offer_commit`, `sign_offer`/`verify_offer`, `make_claim`/`verify_claim`, `verify_claim_view` (the holder's check of the store's claim view before `add_claimed`), `check_secret`, `CodeChain`/`check_reveal` (the device string's `commit` and a claim's `reveal`), `match_code`, `check_add` (conditions 2–5 of the store's claim check, `identity-store/AGENTS.md`), `may_keep_master` (whether the log lets a device key keep the master key: a standing key of the incept, or an `add` whose co-signature is over a claim that said `canKeepMaster`; never the record's kind), `life_may_keep_master` (the one rule on which kinds of key may: a standing key, no bot's, no browser's), `check_keep_master`, `OfferString` (offer string and link), `DeviceString` with `ShownBy` (its `kind`: `device` or `browser`, which the match code covers and the holder's offer kind follows)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              |
| `src/build.rs`           | feature `build`: `*_unsigned` builders, `signing_input`, `attach_proof`, `Signer`, `cosign`, `incept_human`, `add_claimed`, `revoke` (with an optional `since`), `unlink` and `unlink_self` (signed by the key itself), `rotate`, `sign_domain`                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| `src/words.rs`           | feature `words`: `generate`, `parse`, `seed`, `master_key`, `salt`, `next_commitment`, `recovery_secret`, `derive_ed25519`                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                 |
| `src/holder.rs`          | the master key holder's steps as pure functions on text, JSON and bytes (what the coasys.id site runs; features `build`, `words`): `new_master`, `words_of`, `entropy_from_words`, `create_log` (event 0, no device yet; also returns master key 0), `current_master` (the derived `MasterKey { index, secret }` of the words for a log), `open_offer` (a `node` offer the host's managed agent claims), `check_claim`, `sign_add`, `sign_store_request`, `sign_web_login` (a `client: web` login or renew statement for the given master key; a native one is refused). The words' entropy is the 16 bytes of the 12 words; master key *n* is `words::master_key`. Every signing function takes the derived `MasterKey` and refuses (`NotMaster`) one that is not the log's current master at the head; only `create_log` and `current_master` take the entropy. A `Failure{code, reason, detail}` carries a refusal. No device key is made or held here. Needs features `build`, `words`                                                                                                                                                                                                                                                                                                                                                                                                                                         |
| `src/device.rs`          | the new device's side of linking as pure functions, for a surface that cannot export its signing key (a browser's WebCrypto key): `EncKey` (the X25519 key, zeroed on drop), `device_string`, `device_link`, `pre_address`, `pre_auth_bytes`/`pre_auth_header`, `open_message` (offer tickets only), `ticket_scid`, `check_message`, `claim_bytes`/`claim`, `match_code`, `body_hash`, `request_bytes`/`request_header`, `statement_bytes`/`signed_statement` (web statements only), `proof_value`, `open_record`, `picker_devices`. A `*_bytes` function gives the bytes to sign; the function after it takes the signature, checks it and builds the value to send. Needs no feature                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         |
| `src/browser_link.rs`    | the holder's side of "link this browser" (features `build`, `words`): `BrowserLink` (`open` a `sign-in` offer bound to the scanned key plus its sealed ticket, `check_claim`, `approve` with the typed code), `BROWSER_LINK_TTL_S`, `sign_revoke`. It never answers the match code, one `approve` ends it, and `holder::check_claim`/`sign_add` refuse its offers. It takes only a string that says `browser`. A claim that asks for the master key is refused, and `allow_keep_master` too while `link::life_may_keep_master` refuses browsers                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| `src/site_key.rs` | the device key of the coasys.id page that holds the master key (features `build`, `words`): `OwnKeyLink` opens an offer bound to the page's own key, claims it and signs the `add`, with no ticket and no code. `OWN_KEY_OFFER` is the kind of that offer |
| `src/site_record.rs` | the private record on the coasys.id site (features `build`, `words`): `SiteRecord` (`read` → `Listed` with the `hosts`; `write` with `SiteChange`s, always signed by the master key; `written` checks the store's receipt), `Marks` (`Seen` and the newest log head), `recovery_key`, `moved`, `host_url`, `clean_name`. The rules are those of `ad4m-identity-client/src/record.rs`: change them together |
| `src/site_rotation.rs` | the 12 words change the master key on the coasys.id site (features `build`, `words`): `devices`, `WordsRotation` (`first_key`, `next_key`, `build` → the new `MasterKey` and a `Pending`), `settle` (what the log says about a `Pending`: `Done`, `Send`, `Again`), `send_master` (to the apps that proved a copy). The `rotate` and the `revoke` are one append. The rules are those of `ad4m-identity-client/src/flows/{rotate,restore}.rs`: change them together |
| `src/key_log_file.rs` | the key log as a file: `write` (from the store's `LogPage`s), `verify` → `KeyLog`, `KeyLogError`, `KEY_LOG_FILE`. A `LogPage` with the whole log and the member `keyLogFile` |
| `src/wasm/site.rs` | feature `wasm`: the exports of the four site modules, with their TypeScript signatures |
| `src/wasm.rs`            | feature `wasm`: the `KelChain` class (`fold`, `import`), `KelHandle` (`state`, `didDocument(version?, alsoKnownAs?)`), `ed25519Multikey`, and one export per `holder` function (`newMaster`, `masterWords`, `masterEntropyFromWords`, `createLog`, `currentMaster`, `openNodeOffer`, `signStoreRequest`, `checkClaim`, `signAdd`, `signWebLogin`), the `BrowserLink` class and `signRevoke` (`browser_link`), and one export per `device` function (the `EncKey` class holds the X25519 key in WASM memory; no export takes or holds a device's Ed25519 key); each takes its key as an argument and keeps nothing. The npm package `@coasys/identity-wasm` (`identity-wasm/`) is this module built for `web` (its build script passes `--crate-type cdylib` to `cargo rustc`; the manifest stays `rlib` so native consumers link no shared library)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| `tests/common/mod.rs`    | fixed keys, the `Log` builder, the refusal cases, the vector builders and checkers                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         |
| `tests/world_fixture.rs` | an ignored test that writes the browser frame's fixture (`apps/identity-site/tests/fixtures/world.json` in WE): `WORLD_OUT=<path> cargo test -p ad4m-identity-core --features build --test world_fixture -- --ignored`. Rerun it when a seal, receipt or device format changes                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                             |

## Rules

- **No I/O and no clock.** Randomness only in
  `words::generate` (OS source) and in the caller's RNG (`words::generate_with`, `inbox::seal`,
  `record::seal_record`). Every feature builds for `wasm32-unknown-unknown`.
- **One seal.** Everything sealed to an X25519 key goes through `seal.rs`; its `info` is a
  label, `0x00` and the place (`coasys:inbox` + address, `coasys:record` + scid), so a seal for
  one place never opens at another. `hpke` stays on 0.12 (rand_core 0.6, like the rest of the
  workspace); 0.13 moved to rand_core 0.9.
- **Secrets are wiped and never printed.** The words, the seed, a record key, an opened seal's
  plaintext, a record's plaintext, the signing bytes of an inbox payload and a master key decoded
  from the inbox sit in `zeroize::Zeroizing`. A JSON copy of a secret is a `domain::WipedJson`,
  and its text is written by `ad4m_hash_chain::canonical_json_exact` (never `canonical_json`,
  whose growing `String` leaves unwiped copies); `Debug` of `Words`, `Seed`, `InboxBody::Master`
  and `OfferTicket` leaves the secret out (`tests/wiped.rs` watches the allocator).
- **One text per X25519 key.** `decode_x25519_multikey` refuses a non-canonical u-coordinate
  (RFC 7748), and every admission goes through it (a log's `enc` in both replays, a recovery
  key, a claim's `encKey`, a seal's recipient), so code compares keys by their multikey text.
- **Three inbox strings.** `coasys:inbox` signs a payload (and is the seal's `info` label),
  `coasys:inbox-read` signs a pre-join read, and the label `coasys:inbox-address` marks the hash
  of a pre-join address.
- **A message dies by its kind.** `check_payload` refuses a payload whose `sentAt` plus
  `InboxBody::ttl_s` is before `now` (`InboxError::Expired`); a sender writes it to the store
  with the same `ttl`. One signed past the head of the receiver's log is `InboxError::Behind`:
  not judged yet, so a receiver keeps it and reads the log again.
- **A record is wrapped to `record::readers`**: every device key valid at the head without the
  bot mark, plus `"recovery"` exactly when `recoveryKey` is set; a fresh record key and nonce
  every version. The store checks the set with `record::check_sealed`.
- **A record is signed by its writer** (`coasys:private-record`, `record::verify_envelope`): a
  device key without the bot or the sign-in mark valid at the head, or the current master, when it writes.
  `check_sealed` (the store, on a write) verifies the signature against the log at its head;
  the AAD binds `scid`, `version`, `recoveryKey` and `keyHash`. `keyHash` (signed, the hash of
  the record key) makes every reader of one envelope read one plaintext: `open_record` refuses a
  wrap that holds another key.
- **A reader trusts the store's receipt for the seq** (`record::RecordReceipt`,
  `coasys:record-receipt` over `{scid, version, envelope, seq, kelHash, time, store}`, signed by the store's
  head key; `sign_receipt`, `verify_receipt`). `open_record` takes the receipt and the trusted
  store multikeys, checks that the receipt names this scid, version and envelope
  (`envelope_hash`, the signed envelope with `sig`) and that its seq is at or below the
  reader's head and that its log holds `kelHash` there (`KelHash`), then checks the writer at the receipt's seq, not at the head: a record
  written before its writer's revocation or a rotation still opens, unless the revoke's `since`
  is at or before the receipt's `time` (spec K17, `RecordError::Distrusted`; every other refused
  writer is `RecordError::Signer`). A new write is checked at
  the head (`seal_record`, `check_sealed`), so a revoked key cannot write again.
- **The reader's marks are `record::Seen`** (`{version, seq, attestations, holderFacts}`, one
  per identity), because a store can serve back an older envelope whole and picks the `seq` it
  signs, and a writer can put an older holder fact back. `open_record`, and `decrypt_record` for
  a record key unwrapped elsewhere, take `&mut Seen` and refuse a lower version (`Rollback`), a
  receipt seq below `seen.seq` for a writer that cannot write at the head (`Backdated`), a lower
  attestation `n` of a master (`StaleAttestation`) and a verified holder fact with an `n` below
  its device's mark (`StaleHolderFact`). `Seen::check` is the one rule for the envelope;
  `Seen::check_facts` is the one rule for the facts, which are encrypted, so it runs on the
  opened record. Both functions raise the marks only when the record opens. A writer checks the
  receipt for its write (`verify_receipt`), then raises its own with `Seen::of(sealed, receipt)`
  (version, receipt seq, `n`), `Seen::of_facts` (the verified facts of the plaintext) and
  `Seen::raise`, which never lowers one. An unverified fact raises no mark. Storing the marks is
  the client's work, not the core's.
- **A recovery key counts only with the current master's attestation**
  (`record::RecoveryAttestation`, `coasys:recovery-key` over `{scid, recoveryKey, keyId, n}`;
  `attest_recovery_key`, `verify_attestation`, `recovery_of`). A device writer passes
  `recovery_of(old record)` to `seal_record` unchanged. A master writer installs or replaces
  the key with `attest_recovery_key`, which takes the writer's `Seen` and gives `n` one above the
  highest seen of that master, so open the current record first. After a rotation the old attestation no longer counts:
  `recovery_of` gives `None`, and `check_sealed` and `seal_record` refuse it. `open_record`
  still opens such a record, and refuses an attestation no master of the log signed. The store
  lets only a master-signed write change the recovery key. So after a rotation the master's
  holder attests the recovery key with the new master and rewrites the record promptly.
- **The guardians key is the recovery key's twin** (format 2): `SealedRecord.guardians_key` and
  `guardians_attestation`, `"guardians"` in `wrapped`, the same `RecoveryAttestation` type under
  the domain `coasys:guardians-key` (so the two never cross), a counter of its own in
  `Seen.guardian_attestations`, `attest_guardians_key`, `guardians_key_of`. `seal_record` takes
  `impl Into<Specials>`: `None`, a `Recovery`, or `Specials {recovery, guardians}`. Both members are
  left out of the JSON and the AAD while unset, so a record without them keeps its bytes. Its
  secret exists only as Shamir shares (`guardian_shares`: `split_secret`, `combine_secret`,
  `SealedShare`, `HeldShare`; crate `vsss-rs` 5.2.0, GF(2^8), constant time). A guardian keeps
  its shares in `PrivateRecord.guardian_shares`.
- **A device's custody is its own word** (`record::HolderFact` in `DeviceEntry::holder_fact`,
  `coasys:holder-fact` over `{scid, keyId, holdsMaster, masterIndex, vault, n}`). Any writer can rewrite
  every entry, so `holdsMaster` alone proves nothing: `own_fact` answers only a fact the entry's
  own device key signed, naming this identity and key id, that key valid at the head and without
  the bot mark, and `held_master` the index such a fact says the device keeps, only when the
  fact also carries that master's signature over the same bytes (`masterSig`, added by
  `HolderFact::prove`): a device that gave the key up still signs facts, so keeping a master
  is proven by the master, while keeping none needs the device alone. `claims_master` says
  whether the record still says a device keeps one: `holdsMaster: true`, or `false` beside an
  `own_fact` that says it keeps one (the state a write without the fact leaves). The fact's `vault`
  says where the copy is, so a writer cannot move a device's copy to another vault. `n` orders one
  device's facts: the signer takes it above the entry's fact and the writer's mark, and a reader
  that saw it refuses a lower one (`Seen`, above). `next_fact_n` is the one rule for the next
  `n`: past `MAX_SAFE_INTEGER` it is `HolderFactExhausted`, and a fact with such an `n` has no
  signing bytes, so it does not count.
- An internally tagged unit variant ignores extra fields under `deny_unknown_fields`; a kind
  with no fields is an empty struct variant (`DeviceRequestBody::SendMaster {}`).
- The executor and the store enable `build`, never `words`: no node can make the words. Only
  the store enables `stored-fold`.
- A sign-in key is a device key with the sign-in mark (`kind: "sign-in"`, from an offer of kind
  `sign-in`): it only proves that the person is here, and signs web logins and store requests
  (the web-only rule is the host's, `may_sign_for`, not part of the name). The three keys:
  master (changes the ID), device (acts as the person), sign-in (only proves the person is here). Whoever reads a signature as the person's
  word asks `KeyState::speaks_for_person`, never `is_bot` alone. Whoever hands out a master key
  asks `link::life_may_keep_master` or `link::may_keep_master`.
- A bot key is a device key with the bot mark (`kind: "bot"`, `KeyState::is_bot`). Its validity
  is every device key's: from the log's events, never from a clock.
- The DID document is time-free: it lists the keys `key_valid_at` gives at the seq and marks a
  bot key with `coasys:bot`. Bot keys go only in `capabilityInvocation`; masters are never in
  the document. `deactivated` says the log has ended, whatever the version.
- Signed or long-lived data (log events, link anchors, agent records, expressions) carries the
  bare DID, never a DID URL with `src`. `src` belongs only where a reader needs a place to look
  (shared links, QR codes, `alsoKnownAs`).
- `fold(&[Event])` takes typed events; anything from outside goes through `Event::from_json`
  (or `fold_json`/`import_json`), which refuses unknown ops and fields, floats, integers at or
  above 2^53, other kinds, and JSON that does not serialise back to itself (an empty `proof`
  or rotate `unlink` must be left out). That keeps the receiver's hash equal to the sender's.
  Event text goes through `Event::from_json_text` (or serde's `Deserialize` for `Event`), never
  through a `serde_json::Value` first: those refuse an object that names a member twice
  (`DuplicateMember`, rule P6), which a `Value` has already collapsed to its last member.
- `encryption_keys_at` gives the standing keys only, as `keyAgreement` does: a bot has no inbox.
- `verify_claim_view` refuses a view whose `deviceKey` is not a bound offer's `deviceKey`
  (`Bound`): a store can swap the whole key with a fresh co-signature, which only the binding
  catches.
- Wrong `seq`, `prev` and `scid` are the module's `ChainError::Seq`, `Prev`, `WrongChain`; a
  typed event with an integer ≥ 2^53 is `ChainError::Malformed`. Every KEL rule is
  `ChainError::Policy(FoldError)`. `FoldError::name()` is the `reason` of the error code.
- Who signs is checked strictly: each required signer has exactly one proof, and any other
  proof fails the event (`BadProof`).
- `fold_stored` is for a host's own stored, already-verified log only (the identity store on
  a miss in its held folds). It leaves out checks that only refuse: the proofs' signatures, a
  duplicate signing key (a master on `rotate` included, K8; the scan is quadratic over a long
  log), and a duplicate or small-order `enc` (K9; a log stored before those applied stays
  readable). It gives the same chain as `fold` for every log `fold` accepts
  (`tests/fold_stored.rs`). Never use it on events from a
  peer, a client or a wallet: a forged proof or a reused key would pass. Executors and
  wallets use `fold` and `import`. It sits behind the `stored-fold` feature, which only the
  identity store enables, so no other crate reaches it by accident. Every other check runs in
  it, the canonical X25519 encoding included.
- Changing an encoding, a field or a derivation changes the vectors: that is a format change
  and needs the spec updated with it.

## Tests

```bash
cargo test -p ad4m-identity-core --all-features
cargo clippy -p ad4m-identity-core --all-features --all-targets -- -D warnings
cargo fmt -p ad4m-identity-core --check
cargo build -p ad4m-identity-core --target wasm32-unknown-unknown --no-default-features
CARGO_TARGET_WASM32_UNKNOWN_UNKNOWN_RUNNER=$PWD/target/wasm-tools/bin/wasm-bindgen-test-runner \
  cargo test -p ad4m-identity-core --target wasm32-unknown-unknown --features build,words,wasm
```

`tests/holder.rs` takes every step of the master key holder (words, log, node offer, claim check,
`add`, store request, web login; native and wasm32); `tests/wasm_holder.rs` runs the exports
(wasm32, features `wasm,build,words`). `tests/device.rs` and `tests/wasm_device.rs` take a new
device's steps, and `tests/browser_link.rs` both sides of "link this browser" with each attack.
The links against a real store are in `ad4m-identity-client/tests/flows.rs`
(`a_browser_links_through_the_device_module_alone`, `a_phone_page_links_a_browser_at_the_store_and_revokes_it`);
`tests/js/tests/identity-web-login.test.ts` adds a real executor. The private record on the site is
tested against a real store and the client library in `ad4m-identity-client/tests/site_record.rs`
(`--features store`), its exports in `tests/wasm_site.rs`.

**Format 2 (spike).** The cargo feature `format-2` (off by default; `--all-features` turns it on)
makes `format_number("coasys/2")` return 2. Without it every build refuses format 2 with
`Version`, so the store, the executor and the wallet stay format-1 builds. With it, `guard` and
`recover` exist. `fold`, `fold_json`, `import` and `import_json` refuse a `recover` with
`ApprovalsUnchecked`; `fold_with`, `fold_json_with`, `import_with` and `import_json_with` take a
`LogLookup` and run `verify_recover` after the structure rules. A raw `KelChain::append` checks
the structure only, so a host that appends events itself calls `verify_recovers_from` for the
event it appended (`verify_recover` for a log it never saw) next. An
`Approval` names the head of the guardian's log (`GuardianHead`), the guardian signs it, and
`LogLookup::key_listed` answers as of that head, and its `KeyListing::Valid` carries the `Kind` of the guardian's log: `verify_recover` refuses a guardian that is not a person (`GuardianNotAPerson`; `Kind::Group` is reserved, no log has it yet). A format-2 `rotate` may carry `recovery`, which
replaces the policy hash at once; without it the hash stays. `KNOWS_FORMAT_2` tells a crate whether
the core was built with the feature (`identity-store` refuses to compile when the core has it
and the store's own `format-2` feature is off).
`tests/recover.rs` holds the approval rules, the forged variants and the comparison of the three
ways to check an approval; `tests/recover_rules.rs` the `guard`, `rotate` and structure rules of
`recover`; `tests/wasm_recovery.rs` the wasm exports (`foldWith`, `importWith`, `verifyRecover`,
`policyHash`, `approvalBytes`; wasm32, features `wasm,format-2`); `tests/prop_format2.rs` mixes the formats; `tests/format2_off.rs` runs
without the feature; `tests/format2/mod.rs` holds the fixtures and the vector builders of
`vectors/guard.json` and `vectors/recover.json` (`tests/vectors_format2.rs`, native and wasm32 with
`--features build,words,wasm,format-2`; regenerate with `AD4M_IDENTITY_WRITE_VECTORS=1`).
Any `Op` match outside this crate needs arms for `Guard` and `Recover`.

The wasm runner must match the locked `wasm-bindgen` (see `ad4m-hash-chain/AGENTS.md` to
install it). `tests/vectors_fresh.rs` fails when the committed vectors differ from what the
generator builds; after an intended change regenerate and review the diff:
`AD4M_IDENTITY_WRITE_VECTORS=1 cargo test -p ad4m-identity-core --all-features --test vectors_fresh`.
`tests/link.rs` covers offers, claims, the match code, `add_claimed` and each condition of
`check_add`; `vectors/link.json` pins the offer commit, the claim and offer signing bytes,
the match code, the offer and device strings, and the `add` events (device and bot) that
spend a claim.
`tests/inbox.rs` covers seals (round trip, wrong key, wrong address, tampering), every refusal
of `check_payload` (a payload older than its TTL included), offer tickets and pre-join reads;
`tests/record.rs` the wrapping (device
keys and the recovery key, never a bot key), a revoked device and the next version, the AAD,
the key hash, the reader's `Seen` marks (version, backdated receipt, older attestation, older holder fact), the receipt's `kelHash`, a revoke's `since` against the receipt's time,
the store's check and the record JSON; `tests/requests.rs` expiry, `confirm-revoke` keys and `verify_posted`.
`vectors/devices.json` pins them with fixed X25519 secrets and the RNG stream of
`tests/common::TestRng`.
`tests/document.rs` covers the DID document mapping (live, revoked, bot, rotated,
ended, past the head, member order); `vectors/document.json` pins the document and metadata
of the log of `log.json` at the head and after every seq.
`tests/fold.rs` has one test per refusal case and fails if a case in `refusal_cases()` has none.
`tests/fold_stored.rs` pins `fold_stored` to `fold`: the same chain at every seq of a log of
every op, the same refusal for every case but a bad signature or a duplicate key, and the
proofs' presence and purpose still checked.
`vectors/fold.json` holds `cases` (events as JSON values) and `textCases` (events as JSON text,
for what a value cannot hold: a duplicate member name), from `refusal_cases()` and
`text_refusal_cases()`.
