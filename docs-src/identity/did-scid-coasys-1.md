# `did:scid:coasys:1` — format 1 of the Coasys key log

Status: draft for review.
Reference implementation: `ad4m-identity-core` on `ad4m-hash-chain`. Test vectors:
`ad4m-identity-core/vectors/*.json`. Every build of the core (native, `wasm32`, with and
without features) must give the answers the vectors hold.

The spec has three parts, each binding a different party:

- **Part A — Format** (sections 1–12) is normative for every verifier and resolver: the
  identifier, the events, the hashes and proofs, the replay rules, key validity, resolution of
  a DID URL and the DID document. A party that implements Part A can verify and resolve any
  `did:scid:coasys:1` identity without trusting the host it read the log from.
- **Part B — Host profile** (sections 13–14) is normative for hosts: the HTTPS route a host
  serves logs on. Which logs a host admits is host policy; a verifier never checks it.
- **Part C — Wallet profile** (sections 15–17) is informative: how a Coasys wallet derives
  master keys from the 12 words, the signing domains of the rest of the system, and the
  sealed messages and records between a person's devices. A verifier of a log needs none of
  it; it lets wallets and apps interoperate.

The DID method is did:scid (ToIP DID SCID Method Specification, Working Draft 03,
27 April 2025) with the format code `coasys` and version `1`. Documents and metadata follow
W3C DID Core v1.0.

# Part A — Format (normative for every verifier)

## 1. Why a new format

An identity here is one person with one master key that several apps may hold, and many device
keys that the master adds through an offer and a claim. KERI has the rules this needs (a current
key and a committed next key, so the current key alone cannot rotate), and did:webvh has the
encoding the web already reads (JCS, SHA-256 multihash in base58btc, multikeys, Data Integrity
proofs). Neither format carries both: KERI's encodings are its own, and did:webvh has no
device keys added by offer and no committed next key held by the words alone. `coasys/1` is
KERI's rules in did:webvh's encoding, with no witnesses, no consensus and no service endpoints.

### What a change of host may not do

A DID names no host, and a log is valid wherever it is read. So a host can move, change its
storage or change its policy, and every identity stays the same. A change to any of these
needs a new format version. A later format continues the same log, so a person keeps the same
DID: the `1` in `did:scid:coasys:1:<scid>` is the format of event #0, not of the whole log
(section 5, "Later formats"):

- the events, the hashes, the SCID, the proofs, the replay rules and the key encodings
  (sections 2–7);
- an address of a host or a store inside the DID or inside an event: hosts are named only by
  `src` (section 8) and by a resolver's configuration;
- a key type that format 1 refuses (the passkey key, section 2).

Parts B and C, a host's storage and a host's admission policy can change without a new format
version. A host moves its identities to new storage by replaying their logs: the Coasys
identity store does it with `identity-store export` and `identity-store import`.

## 2. Identifier and encodings

| Item | Encoding |
|---|---|
| Identity | `did:scid:coasys:1:<scid>` |
| SCID, event hash | base58btc of a SHA-256 multihash (`0x12 0x20` + 32 bytes), no multibase prefix (`Qm…`) |
| Signing key | multikey `z` + base58btc(`0xed 0x01` + 32-byte Ed25519 public key) (`z6Mk…`) |
| Encryption key | multikey `z` + base58btc(`0xec 0x01` + 32-byte X25519 public key) (`z6LS…`) |
| Passkey key (reserved) | multikey `0x80 0x24` + 33-byte P-256 key (`zDn…`); format 1 refuses it |
| Device key as an author | `did:key:<signing multikey>` |
| Key id | `m<n>` for master key *n*; `d<n>` for device keys, in order of addition, never reused |
| Verification method | `<did>#<keyId>` |
| Proof value | `z` + base58btc(64-byte Ed25519 signature) |
| Salt in a commitment | base58btc of 16 bytes, no multibase prefix |

An encryption key is the canonical u-coordinate of RFC 7748: the top bit of its last byte is
clear and its little-endian value is below 2^255 − 19. Any other 32 bytes name a point that a
canonical value also names, so they are no encryption key: not in a log (K9), as a recovery key
or as the recipient of a seal. One key so has one multikey, and equal texts mean equal keys.

Canonical form: RFC 8785 (JCS) for every object that is hashed or signed. A hashed or signed
object holds no floating-point number and no integer at or above 2^53.

## 3. Events

A log is a list of JSON objects, one per event, in `seq` order. Every event has exactly these
members, and no others:

| Member | Type | Meaning |
|---|---|---|
| `format` | string | `"coasys/1"` |
| `scid` | string | the SCID of the log |
| `seq` | integer | 0 for the first event, then +1 |
| `prev` | string or null | the hash of the event before; `null` at seq 0 |
| `op` | string | one of `incept`, `add`, `revoke`, `unlink`, `rotate` |
| *op members* | | below |
| `proof` | array | Data Integrity proofs; left out only on an unsigned event, never empty |

| `op` | Members | Signed by |
|---|---|---|
| `incept` | `kind: "human"`, `master` (signing multikey), `next` (commitment), `add` (the device keys the person starts with, none or more, no bot key) | master #0 and each listed device key |
| `add` | `add` (exactly one device key), `offer` (offer id), `coSig` (the claim co-signature of device linking) | the current master key |
| `revoke` | `revoke` (one or more device key ids), `since` (integer ms since the epoch; left out when absent) | the current master key |
| `unlink` | `unlink` (one device key id) | the current master key, or the named key itself |
| `rotate` | `master` (the revealed key), `salt`, `next` (commitment or `null`), `unlink` (device key ids; left out when empty) | the revealed key |

A device key has one of three flat forms, and no other member:

```json
{ "id": "d1", "sign": "z6Mk…", "enc": "z6LS…" }
{ "id": "d2", "sign": "z6Mk…", "enc": "z6LS…", "kind": "bot" }
{ "id": "d3", "sign": "z6Mk…", "enc": "z6LS…", "kind": "sign-in" }
```

The first is a standing key, the second a bot key: a device key with the bot mark. The third is
a sign-in key: a device key with the sign-in mark. It only proves that the person is here: it
signs logins and reads at the store, and nothing it signs besides counts as the person's word.
The three keys are named for what they may do: the master key changes the ID, a device key acts
as the person, a sign-in key only proves that the person is here. The name says nothing of where
the key is stored. The key log keeps the mark for good, so it names the key's power, never its
place. Which logins a host admits a sign-in key for is the host's rule (an executor admits it for
a web login only, section 11); it is no part of the name. All are valid until an event ends them: a key's validity over time comes from the log's ordered
events, never from a reader's clock. A log holds nothing else: no names, device
models, addresses, endpoints, emails or free text. The private record, kept outside the log,
holds names. `fold` does not read `offer` or
`coSig`; the store checks them against the claim (the claim check, listed in
`identity-store/AGENTS.md`).

## 4. Hashes, the SCID and proofs

- **Event hash**: `multihash_b58(sha256(JCS(event without "proof")))`. A receiver always computes
  it itself.
- **SCID** (did:webvh's method): build event #0 with `"scid": "{SCID}"` and no `proof`;
  `scid = multihash_b58(sha256(JCS(event)))`; put the value into `scid`. Event #0's hash then
  covers the final value. Every later event repeats it.
- **Proof** (`eddsa-jcs-2022`): `{ type: "DataIntegrityProof", cryptosuite: "eddsa-jcs-2022",
  verificationMethod: "<did>#<keyId>", proofPurpose: "assertionMethod", domain: "coasys:kel",
  proofValue }`. The key signs `sha256(JCS(proof without proofValue)) ‖ sha256(JCS(event without
  proof))` with Ed25519; the verifier uses strict verification. A proof has no other member.
- **Next-key commitment**: `next = multihash_b58(sha256(JCS({"key": master_n, "salt":
  base58btc(salt_n)})))`.

## 5. Replay rules

A verifier replays a log from #0 and refuses the whole log at the first event that breaks a
rule. Each rule names the error that the reference implementation returns
(`ChainError` from the hash-chain module, or `ChainError::Policy(FoldError)`).

**Parsing** (an event given as JSON):

- **P1** No floating-point number (`Format(Float)`) and no integer at or above 2^53
  (`Format(BigInteger)`) anywhere in the event.
- **P2** `format` is `"coasys/1"` (`Format(Version)`). A format-1 verifier reads `format`
  first, before the other rules, so a later format is named with its `seq` whatever else the
  event holds (later formats, below).
- **P3** `op` is one of the five (`Format(UnknownOp)`); the event holds only the members of section 3
  for its op (`Format(UnknownField)`); each member has its type (`Format(Missing)`,
  `Format(Type)`).
- **P4** A device key holds only `id`, `sign`, `enc`, `kind` (`Format(UnknownField)`);
  `kind` is `bot`, `sign-in` or absent (`Format(UnsupportedKind)`); any other value, including
  `browser`, is refused.
- **P5** `kind` of an `incept` is `human`; `group` is reserved (`Format(UnsupportedKind)`).
- **P6** The event serialises back to exactly the JSON it came from: an empty `proof` or an
  empty `unlink` on `rotate` is left out, never written as `[]` (`Format(NotCanonical)`).
  Without this, a receiver's hash could differ from the sender's. The event's text is I-JSON
  (RFC 7493): no object in it names a member twice (`Format(DuplicateMember)`), checked on the
  text before it is parsed into a value, since a parser keeping the first of two members and one
  keeping the last would read two different events from the same bytes.
- **P7** The canonical JSON text of the event (section 4), proofs included, is at most
  65 536 bytes (`Format(TooLarge)`). `offer` and `coSig` have no length limit of their
  own (`salt` has: K13), so this limit stops one signed event from growing without bound.

**Order and links** (the hash-chain module, before any rule below):

- **L1** The log is not empty (`Empty`). Every event has a canonical form (`Malformed`).
- **L2** #0 has `seq: 0` and `prev: null` (`Seq`, `Malformed`). Each later event has `seq` = the
  previous + 1 (`Seq`), `prev` = the previous event's hash (`Prev`) and the log's `scid`
  (`WrongChain`).

**Event #0**:

- **K1** It is an `incept` (`Format(NotIncept)`), and its `scid` is the SCID of section 4
  (`Format(Scid)`).
- **K2** `master` is an Ed25519 signing key (`UnsupportedKeyType`); `next` is a SHA-256
  multihash (`Format(BadHash)`). `add` may list no key: a person who starts at the coasys.id site
  has no device key until a host makes one.
- **K3** No listed key carries the bot mark (`BotInIncept`) or the sign-in mark
  (`SignInInIncept`).
- **K4** It carries one proof by `m0` and one by each listed key, and no other
  (`MissingProof`, `BadProof`).

**Every event**:

- **K5** Nothing follows a `rotate` with `next: null` (`Ended`).
- **K6** `format` is `coasys/1` (`Format(Version)`); an `incept` appears only at #0
  (`Format(InceptAfterGenesis)`). Event #0 is always `coasys/1`.
- **K7** Key ids: device keys take `d1`, `d2`, … in order of addition across the whole log
  (`KeyIdOrder`); masters take `m0`, `m1`, … in order of rotation. No id returns.
- **K8** One key, one place: a signing multikey appears at most once in a log, as a master or a
  device key, revoked or not (`DuplicateKey`).
- **K9** Key types: every `sign` and `master` is an Ed25519 signing multikey, every `enc` an
  X25519 multikey (section 2) that is not a small-order point (`UnsupportedKeyType`). A full check also
  refuses an `enc` that any key of the log has held, standing or ended (`DuplicateKey`). Whoever
  held an ended key may still hold its X25519 secret, so a new reader with that `enc` would let
  them open every later record. A device that is linked again (a custody service included)
  makes a new X25519 key for the new link. A log that already shares an `enc` between keys
  fails a full replay (`DuplicateKey`); only a host that replays its own stored log reads it
  ("Replay of stored events"). Revoking and linking again adds events and does not remove the
  event that shares the `enc`, and this specification defines no repair yet. A record write is
  refused while a standing reader's `enc` is shared.
- **K10** Proofs: each required signer has exactly one proof naming `<did>#<keyId>`, with
  `proofPurpose: "assertionMethod"`, domain `coasys:kel` and a valid signature by its key
  (`MissingProof(id)` when absent, `BadProof(id)` otherwise). A proof by any other key fails
  (`BadProof`). A device key signs its own identity's log after #0 only to `unlink` itself (K16).

**Per op**:

- **K11** `add` lists exactly one key (`AddNotOne`) and is signed by the current master only.
- **K12** `revoke` names at least one key (`Format(EmptyRevoke)`), each a device key of this
  log (`UnknownKey`) that no earlier revoke ended (`RevokedKey`); an unlinked key may be
  revoked. Signed by the current master. `since`, when present, is an integer below 2^53.
  The log does not read it (the core reads no clock); a store that appends the event checks it
  (K17).
- **K13** `rotate`: `salt` is base58btc of 16 bytes (`Format(BadSalt)`); `master` and `salt`
  hash to the stored `next` (`NextMismatch`); the revealed key signs as `m<n+1>`; its `unlink`
  follows K16 (an unknown, revoked or already unlinked key is refused); `next` is a multihash or `null`.
- **K16** `unlink` names one device key of this log (`UnknownKey`: a master key is not one)
  that no event ended: not revoked (`RevokedKey`), not unlinked (`UnlinkedKey`). It is signed
  by the current master or by the named key itself, with exactly one proof (K10): a proof by
  any other key fails. A key that is unlinked signs nothing new.
- **K17** The time of a `revoke`'s `since` is the store's, not the event's: the store that
  appends a `revoke` refuses a `since` later than its own append time of the event, or before
  its append time of the `add` of any key the event names (there is no other lower bound). Omitted, `since` means the append time of the revoke. `since` is
  the time from which the person no longer trusts the key; a reader uses it for links it
  received at or after that time (the executor's link rules), and for a private record the store
  accepted at or after it (section 17).

**Effects**:

- `incept`: master #0 and the listed keys take effect at seq 0; `next` is stored.
- `add`: the key takes effect at its seq.
- `revoke`: each key stops at its seq, unless an `unlink` stopped it earlier.
- `unlink`: the key stops at its seq: valid below it, as for a revoke.
- `rotate`: master *n* stops and master *n*+1 starts at its seq; the keys it unlinks stop as for
  an `unlink` (never revoked: links anchored before it stay valid); `next` is
  replaced. With `next: null` the log ends: every key stops at that seq.

### Later formats

Each event names its own format, `"format": "coasys/<n>"`. A later format `coasys/<n>` (n > 1) may
follow `coasys/1` events in the same log and never precedes one; along a log the number never
goes down. One hash chain, one seq space, one DID. Each event's hash is defined by its own
format, and the next event's `prev` is the hash of the event before it under that definition.
Frozen for every later format, because a format-1 build reads only these members to name it
(and otherwise sees a broken log and gives final verdicts):

- each event is a JSON object, one per entry of the store's page;
- it has a top-level string member `format` with the value `coasys/<n>`, n from 2 to 9999 in
  decimal without a leading zero;
- it has a top-level integer member `seq`, above 0.

Example: `{"format":"coasys/2","seq":5,...}` names format 2 at seq 5; `{"format":"coasys/2","seq":"5"}`,
`{"format":"coasys/02","seq":5}` and `{"format":"coasys/2","body":{"seq":5}}` do not.

Nothing else is frozen across formats. The rules of format 1 (P1–P7, K1–K15) apply to the
events of format 1; a later format defines its own for its events.

#### Format 2: `guard` and `recover` (spike)

Format 2 adds two ops, for social recovery by guardians. A build accepts format 2 only when it
is built with the cargo feature `format-2`; every other build refuses a format-2 event with
`Version`, and names it as a later format (above). Format 2 is not released.

- **Hash.** The same as format 1: `multihash(SHA-256(JCS(event without proof)))`. The first
  format-2 event has `prev` = the format-1 hash of the event before it. No earlier hash changes.
- **Format.** The first event (`incept`) is format 1. Later events use the format of the log
  or a higher one; a lower number is refused (`FormatDecrease`). `guard` and `recover` are
  format-2 ops; under `coasys/1` they are unknown ops. The other ops (`add`, `revoke`,
  `unlink`, `rotate`) keep their members and rules in format 2.
- **`guard`.** `{"op":"guard","recovery":<hash>}`, signed by the current master. `recovery` is
  `multihash(SHA-256(JCS(policy)))` of a guardian policy `{guardians, threshold, delayS, salt}`:
  `guardians` are DIDs, sorted, without duplicates and without the owner's DID; `threshold` is
  from 1 to the number of guardians; `delayS` is a number that the fold carries and does not
  read; `salt` is 16 random bytes in base58btc. The policy stays private. A later `guard`
  replaces the commitment.
- **`recover`.** `{"op":"recover","policy":<policy>,"newMaster":<key>,"next":<hash>,
  "nonces":[<nonce>],"approvals":[{"guardian":<DID>,"keyId":<id>,"head":{"seq":<n>,"hash":<hash>},
  "nonce":<nonce>,"vrc":<Vrc>,"sig":<base58btc>}],"unlink":[<key id>]}`. It has
  no proof by a key of this log. Its one proof is by `newMaster`, with id `m<n>` of the master
  that it adds. The fold checks, in this order: a `guard` is in force; the hash of `policy`
  equals the latest `recovery`; the policy is valid; the approvals are by distinct guardians of
  the policy, sorted by DID, none by the owner, and at least `threshold`; the nonces (each
  approval has one, listed in `nonces`, and none repeats; `nonces` lists no other); the
  credential of each approval (it links the guardian and the owner, and it checks); `newMaster`
  is a new Ed25519 key; `unlink` lists exactly the device keys that are active before the event; the proof.
  The event ends every device key (at its seq, as `unlink`), ends the master, adds `newMaster`
  with commitment `next`, and clears the `guard`. The DID stays.
- **Approval.** A guardian signs
  `JCS({scid, prev, newMaster, next, guardian, guardianHead, nonce, vrc})` in the domain
  `coasys:recover-approval` (section 16) with a device key. The statement names the identity,
  the head that the recover follows, the new keys, the guardian, the guardian's own log head
  (`guardianHead`, `{seq, hash}`; the approval carries the same `head`), the in-person `nonce`
  that the recovering device showed this guardian, and `vrc`, the id of the guardian's
  relationship credential with the owner (the approval carries the credential itself). So an
  approval does not carry to another identity, another head, another new master, another
  guardian, another nonce or another credential. The `nonce` is 16 random bytes in base58btc;
  the recovering device issues one for each guardian and lists them in the `recover`.
  The credential must link exactly the guardian and the owner (else `CredentialNotBetween`) and
  must check as a relationship credential (else `CredentialInvalid`); the owner's own log up to
  the event before the `recover` answers for the owner's end. A guardian without a credential
  gives `ApprovalNoCredential`; a missing or malformed nonce gives `ApprovalNonceMissing`; a
  nonce that `nonces` does not list gives `ApprovalNonceNotIssued`; a nonce that two approvals
  or two list entries share gives `NonceReused`; a listed nonce that no approval uses gives
  `NoncesUnused`. The age of the credential is not a fold rule (the fold reads no clock): the
  store refuses a credential that is younger than its change delay at the time of the accept
  and of the sweep (`CredentialTooYoung`; `check_credentials_old_enough`). A verifier
  gets the guardian's log (a `LogLookup`) and asks `key_listed(guardian, keyId, head.hash)`. The log
  must contain `head` at its `seq` (else `GuardianHeadNotInLog`; a head of a fork is not in the
  log). The key must be a device key that the log listed at `head.seq` (added at or before it,
  not a bot key, not a sign-in key). A key that the guardian revoked or unlinked at a seq up to
  `head.seq` is refused (`GuardianKeyRevoked`). A key revoked after `head.seq` stays valid for
  this approval. The guardian's log must be of kind person (the `Kind` of its `incept` is
  `Human`), else `GuardianNotAPerson`; the policy is a hash until a `recover` reveals it, so the
  rule cannot be checked at `guard`. The fold checks the structure only; the guardians' logs are checked by
  `verify_recover` (every `recover` of a log) or `verify_recovers_from` (those from a seq on;
  see `format-2-guardian-check.md`).
- **`rotate`.** A `rotate` by the committed next key stays valid at any seq, also after a
  `guard`: the 12 words win every race. A format-1 `rotate` does not change a `guard`. A
  format-2 `rotate` may have the member `recovery` (a hash, as in `guard`): then the policy
  hash is replaced at once by that value, and the former `guard` is void; without the member
  the hash stays. A `rotate` with `recovery` is a format-2 event: a `coasys/1` event with the member
  is refused as an unknown member, and a fold of it under format 1 gives `OpNotInFormat`. A holder of the 12 words so replaces a thief's `guard` in the same event
  that takes the identity back.
- **The store holds a `guard` and a `recover`.** The shared identity store does not append them
  when it gets them. It accepts them on `POST /v1/logs/{scid}/pending` (the event as the body),
  holds a `guard` for its change delay (7 days by default) and a `recover` for the `delayS` of the
  policy cut to its own range (24 hours to 30 days by default), and appends the event at that
  time, in one transaction, after replaying it and checking the approvals of that `recover` again (`verify_recovers_from`:
  it needs the logs of its own guardians only). The master
  key cancels a waiting event; any other event that appends first makes it fail. For an
  approval of the `recover` it checks, the store also asks that the guardian's key is valid at
  the head of the guardian's log that it holds now, so a thief cannot name a head from before
  the guardian revoked the key. It also asks that the credential of each approval is at least
  the change delay old (`issuedMs` to its own clock). The store tells the devices of the identity about each change of
  a waiting event with a `PendingNotice` in their inbox. The store signs it with its store key
  (`by.keyId` is that key; a reader checks it against the store keys it trusts and refuses it
  without one) and lists it with the writer kind `store`. A notice is a hint: `GET /pending`
  gives the truth. The store's import and export carry the waiting events with their times. The fold reads no clock: the delay is the store's rule
  (`identity-store/AGENTS.md`, "Pending events").
- **The executor and the client.** An executor built with the feature `format-2` folds a log
  that holds a `recover` with the logs of the approving guardians, read from the store; a
  guardian log that it cannot read, or that holds a `recover` itself, makes the fold fail.
  The policy is not in the log, only its hash: the owner keeps it in the private record
  (`safeguards.guardians`) and passes it to the `recover`. The client's flows are
  `GuardiansFlow` (a `guard`; it names only people with whom the owner holds a relationship
  credential, and splits the guardians key among them), `approve` (a guardian's device key,
  through the executor call `identity.approveRecovery`, which signs only a `recover` that
  extends the head the executor reads, with the nonce of the ask and the guardian's credential
  with the owner; it also gives back the guardian's share, sealed to the share key of the
  ask), `recover` (signed by the new master key from new 12 words; it lists the nonces it
  issued and refuses an approval with another; the store holds it), `recover_record` (after the
  `recover` landed: it combines the shares and restores the old record) and
  `cancel` (the current master key). The recovering device shows each guardian one ask: the
  head, the new master key, the nonce and the share key, in one handover. `identity.pending` and `identity.status` list the waiting
  events (`PendingChange`: `id`, `kind`, `dueAtMs`, `state`). After the `recover` every device
  key is unlinked, and a new device enrols with `RestoreFlow::start_of`.

## 6. Key validity

`fold` gives the state after the head: every master and device key with the seq that added it
and the seq that ended it, whether a key carries the bot or the sign-in mark, `next`, and `ended`.

- `key_valid_at(k, s)`: `k` (a key id or a signing multikey) was added at or before `s` and not
  revoked, rotated out, unlinked or ended at or before `s`. A key revoked or unlinked at *N* stays
  valid below *N*.
- The current master is the last master, until the log ends.

## 7. The `coasys:kel` domain

Every signature names its domain and every verifier states the domain it expects. Log events
sign with the Data Integrity proof of section 4 under `coasys:kel`. A verifier of a log needs
no other domain: a log proof under any other domain fails (K10), and a signature under
`coasys:kel` never verifies in another domain. The other domains of the system are listed in
Part C (section 16).

## 8. Resolution

A DID URL of this format is the DID followed by optional DID parameters and an optional
fragment: `did:scid:coasys:1:<scid>[?<params>][#<keyId>]`. The resolver reads two
parameters: `src` (where to look) and `versionId` (which version). The DID itself is the part
before `?` and `#`; it is what the document's `id` holds, whatever `src` the URL carried.

1. **Sources.** The resolver takes the sources in this order: the `src` of the DID URL, then
   each `src` the caller supplies, then the resolver's configured hosts. A parameter value is
   percent-decoded first.
   - A `src` without a scheme is an HTTPS base URL with its `https://` left out:
     `store.example` is `https://store.example`, and `store.example:8443/logs` is
     `https://store.example:8443/logs`. A `src` has a scheme when it starts with an RFC 3986
     scheme and a `:` that is not followed by a port number (digits, then `/` or the end).
   - `https:` is the HTTPS base URL as written.
   - Any other scheme names an adapter (another DID method, a peer-to-peer transport). The
     resolver uses only the adapters it has; a source with an unsupported scheme is skipped,
     as if it held no log, and the resolver tries the next one.
2. **Retrieval over HTTPS.** For an HTTPS base `B` (without a trailing `/`), the resolver
   requests `GET B/v1/logs/<scid>?from=0`, then pages with `from` = the seq after the last
   event it received, until a page holds no more events. The response body is a `LogPage`
   (section 13). `404` means the source holds no log. Any other status, or a body that is not a
   `LogPage`, means the source gave no valid log. A resolver bounds the pages and bytes it
   reads from one source.
3. **Verification.** The resolver folds the events with the rules of section 5, each event
   parsed as JSON under P1–P7. Event #0 must give the SCID of the DID. Any failure means the
   source gave no valid log: the resolver skips it and tries the next source. It may stop at
   the first source that gives a valid log or read further sources for a longer one. Of two
   valid logs where one is a prefix of the other, it keeps the longer. Two valid logs that
   differ at one seq are a fork: the resolver keeps the log it held first, whichever is longer,
   and reports the fork in the DID resolution metadata (`coasys:fork`: the seq and the two
   event hashes). Both must be valid: the competing event must replay on the prefix below it,
   proofs included. A different event there that does not is no fork (anyone can write one
   without a key); the source gave no valid log and is skipped.
   A source that answers less than the resolver holds (a head below its own, or no log) is no
   fork by itself: a host restored from a backup does so. Its head is compared with the held
   log at the head's own seq. The same hash there: the source is behind on the held branch; the
   resolver keeps its log, records nothing and tries the source again later. Another hash: a
   head names a hash, not an event, so the resolver reads the source's events up to that seq;
   one that differs from the held log and replays on the prefix below it is a fork (reported
   with that seq and the two event hashes). Without such an event the source is skipped as
   conflicting, and nothing is recorded.
4. **The DID document.** The resolver derives the DID document (section 9) from the state
   after the head. With `versionId=<seq>`, it derives it from the state after that seq.
   DID Core defines `versionId` only as an identifier of a version of the DID document and
   leaves its form to the method. In this method a version is a seq of the log: version *n*
   is the DID document of the state after event *n*, so every event makes one version, and
   versions are ordered as the log is. A
   `versionId` that is not a decimal integer is `invalidDidUrl`; a seq past the head of the
   log the resolver holds is `notFound`. A fragment `#<keyId>` dereferences the verification
   method with that id in the chosen document: `?versionId=4#d3` is `#d3` as of seq 4, which is
   what a signature anchored at seq 4 needs.
5. **Metadata.** DID document metadata holds `versionId`, the seq of the version used;
   `nextVersionId`, the seq after it when the log holds one; and `deactivated`, true when the
   log has ended (a `rotate` with `next: null`). `deactivated` describes the DID, not the
   version: an earlier version of an ended log still lists its keys, with `deactivated: true`.
   DID Core makes `versionId` and `nextVersionId` strings, so seq 4 is `"4"`. The log holds no
   time, so the resolver does not support `versionTime` and refuses it with `invalidDidUrl`;
   `created` and `updated` are absent for the same reason. A host's `appendedAt` is the host's
   claim, not part of the verifiable history.
6. **What a host can do.** A host can withhold events or serve an older head, signed or not (a
   signed head proves the host held it, not that it is the latest, section 13). It cannot forge
   an event: every event carries proofs by keys the state before it names, and event #0 hashes to
   the SCID in the DID. The resolver must not trust a host for anything except the bytes it
   returns, and checks every byte itself.

## 9. DID document

The DID document of a log at seq *s* is a pure function of the state after *s* and of the
`src` list the resolver's caller gives, which fills only `alsoKnownAs`. It reads no clock. The
reference is `ad4m_identity_core::did_document`.

| Log item at *s* | DID document | Why |
|---|---|---|
| Standing device key `dN` valid at *s* (`key_valid_at`) | `verificationMethod` `#dN`: `Multikey`, `publicKeyMultibase` = its `sign`. Listed in `authentication` and `assertionMethod` | devices sign as the person: links, records, logins |
| Bot key valid at *s* | `verificationMethod` `#dN` with `"coasys:bot": true`. Listed only in `capabilityInvocation`, never in `authentication` or `assertionMethod` | a bot is not the person: a generic verifier must not take a bot's statement as the person's |
| Sign-in key valid at *s* | `verificationMethod` `#dN` with `"coasys:signIn": true`. Listed only in `authentication` | it logs the person in on a page; it asserts nothing for them |
| The `enc` key of each standing key and each sign-in key | `verificationMethod` `#dN-enc`: `Multikey`, `publicKeyMultibase` = its `enc`. Listed in `keyAgreement` | where messages to the person are sealed. A bot's `enc` key is absent: a bot has no inbox, and a message to the person must not reach one |
| A key revoked, rotated out, unlinked or ended at or before *s* | absent | a document describes one state; a document of an earlier version lists it |
| Masters `mN` | absent | masters control the log, not the subject's statements; the log never lets them sign for the person |
| Next-key commitment | absent | a log parameter, not a key |
| Ended log | no verification methods, every relationship empty; metadata `deactivated: true` | DID Core's deactivation |
| `id`, `controller`, each method's `controller` | the DID | self-controlled |
| `alsoKnownAs` | the DID URLs with `src` the caller gives (other hosts of this DID) | where else to look |

A content signature by the person (a link, a record, a native login) is valid only under a
standing device key (`KeyState::speaks_for_person`).
A master key signs log events and offers only, so a verifier that finds the signer of content
must not accept a master key (`KeyState::device_key_id_of`, not `key_id_of`).

Methods are listed in key order (`d1`, `d2`, …, by number), each key's signing method before
its `-enc` method. Method ids are relative DID URLs (`#d1`), resolved against `id`. The
JSON-LD form has `@context` first, then `id`, `controller`, `verificationMethod`,
`authentication`, `assertionMethod`, `keyAgreement`, `capabilityInvocation` (each written even
when empty) and `alsoKnownAs` (left out when empty). A method has `id`, `type`, `controller`,
`publicKeyMultibase`, then `coasys:bot` on a bot key or `coasys:signIn` on a sign-in key.

Example: the log of `vectors/log.json` at `versionId=3` (`vectors/document.json`):

```json
{
  "@context": [
    "https://www.w3.org/ns/did/v1",
    "https://w3id.org/security/multikey/v1",
    "https://coasys.id/ns/did-scid-coasys/v1"
  ],
  "id": "did:scid:coasys:1:QmRr6vq8rZSbrmxT9tpkFVuB3j4zt4vZTuJWMRbRNCPi2c",
  "controller": "did:scid:coasys:1:QmRr6vq8rZSbrmxT9tpkFVuB3j4zt4vZTuJWMRbRNCPi2c",
  "verificationMethod": [
    {
      "id": "#d1",
      "type": "Multikey",
      "controller": "did:scid:coasys:1:QmRr6vq8rZSbrmxT9tpkFVuB3j4zt4vZTuJWMRbRNCPi2c",
      "publicKeyMultibase": "z6MkoLDHstjfesQKtngXMequRUhP96dNkWrGDghVxxCoksYQ"
    },
    {
      "id": "#d1-enc",
      "type": "Multikey",
      "controller": "did:scid:coasys:1:QmRr6vq8rZSbrmxT9tpkFVuB3j4zt4vZTuJWMRbRNCPi2c",
      "publicKeyMultibase": "z6LSoKsNQ3ZWym1Qsf7fL6ajAHqjpzaudw4hEvtzA8ejGDgz"
    },
    {
      "id": "#d3",
      "type": "Multikey",
      "controller": "did:scid:coasys:1:QmRr6vq8rZSbrmxT9tpkFVuB3j4zt4vZTuJWMRbRNCPi2c",
      "publicKeyMultibase": "z6Mkmu4QQQajcBEcm7r2iumaUyNZ45t5tUuojTUUSzdX3kYr",
      "coasys:bot": true
    }
  ],
  "authentication": ["#d1"],
  "assertionMethod": ["#d1"],
  "keyAgreement": ["#d1-enc"],
  "capabilityInvocation": ["#d3"],
  "alsoKnownAs": [
    "did:scid:coasys:1:QmRr6vq8rZSbrmxT9tpkFVuB3j4zt4vZTuJWMRbRNCPi2c?src=store.example"
  ]
}
```

Its metadata: `{"versionId": "3", "nextVersionId": "4", "deactivated": true}` (the log of
the vectors ends at seq 6).

The context `https://coasys.id/ns/did-scid-coasys/v1` defines the extension properties. The
identity site serves the file `docs-src/identity/did-scid-coasys-v1.jsonld` of the AD4M
repository, unchanged, at that URL (media type `application/ld+json`):

```json
{
  "@context": {
    "@version": 1.1,
    "@protected": true,
    "coasys": "https://coasys.id/ns/did-scid-coasys/v1#",
    "coasys:bot": {
      "@id": "coasys:bot",
      "@type": "http://www.w3.org/2001/XMLSchema#boolean"
    },
    "coasys:signIn": {
      "@id": "coasys:signIn",
      "@type": "http://www.w3.org/2001/XMLSchema#boolean"
    }
  }
}
```

`coasys:bot` marks a bot key, `coasys:signIn` a sign-in key. No other method carries them.

## 10. Where `src` goes

Signed or long-lived data carries the bare DID, never `src`: log events, proofs, link anchors,
agent records, expressions. A `src` there would disclose one host choice in every copy of the
data and freeze it in signed bytes, so a later move of the log would leave stale hints that
nobody can correct. A DID URL with `src` is for telling a reader where to look: a shared link,
a QR code, a profile card, the `alsoKnownAs` of the DID document. A resolver that gets a bare
DID uses its caller's sources and its configured hosts.

### Anchors

A content anchor is one integer that a signed piece of content (an agent record, a link)
carries with its signature: the seq of the signer's identity log that the signer knew when it
signed. It places the signature at a position in the log, so revocation is checked without
clocks.

- A signature by a device key `k` of identity X, anchored at seq `s`, holds only when X's log
  lists `k` and `key_valid_at(k, s)` (section 6). A key revoked or unlinked at *N* signs
  nothing valid anchored at or after *N*; content anchored below *N* stays valid.
- An anchor past the head of the log the verifier holds is refused.
- The signer picks the anchor, so the anchor alone cannot stop a holder of a revoked key from
  backdating new content to a seq below *N*. A host that admits signed content can order
  arrivals, as host policy (section 14): when the content arrives it also checks `k` listed
  and valid at the head of the log it holds, and refuses the content otherwise, whatever
  anchor it names. The Coasys identity store does so for agent records. A revoked key so
  cannot backdate new content past such a host; readers check at the anchor and may rely on
  its admission for arrival order. Admission never changes whether a signature holds.
- A reader that first sees a signature after the key's revocation, anchored before it, and
  did not get it through such a host, may flag it. That is the reader's policy; the signature
  holds.

The anchor carries no DID, key id or hash. The identity is known from the content: a record is
keyed by its did:scid, and a link's author key maps to its identity through a key lookup that
the verifier confirms against the log (a key enters a log only with its own co-signature). The
key id is read from the log, which lists the signing key. A hash would only tell forked
branches apart, and a fork is only detected, never resolved (sections 8 and 11): the store
keeps the branch it held, and a fork by the current master freezes the identity there until a
`rotate` (section 14), so a hash would add bytes to every record and link and enable no check.

The anchor is not a parameter of the signer's `did:key`. A `did:key` has one fixed DID
document, so a version of it means nothing, and the `did:key` method defines no DID parameters.
The anchor is a version of the identity's log. As a DID URL it is
`did:scid:coasys:1:<scid>?versionId=<s>#<keyId>`: the signing key's verification method in the
DID document at version *s* (section 8). That is the DID URL a W3C Data Integrity proof names
in `verificationMethod`, so a system that verifies signatures by DID URL gets the same check.
Content carries only the integer, inside the signed bytes. A verifier or an exporter derives the
DID URL from the identity, the anchor and the key id that the log lists for the signing key.

## 11. Security and privacy

- A store can withhold events but cannot add one: every event carries proofs by keys the state
  before it names. A verifier re-checks everything a store serves.
- Forks (two valid events at one seq) are detected, never resolved, by the hash-chain module;
  a shorter peer log never truncates a held one, and is no fork unless it holds a valid
  different event at a seq both hold.
- A format-1 verifier that meets the first later-format event of a log refuses it (a
  `Format(Version)` that names the event's `seq`, as `later_format` does for `coasys/<n>`, n > 1,
  at a seq above 0) and keeps the log before it. It signs no key-log event on that identity:
  an event signed against the earlier prefix would rival the later-format event at the same
  seq. A signature by a key that only the later events list is "can't check" (the key is not
  found), never "not listed", and is judged again once the log reads. The effect is wider than
  those keys: no refresh of that log succeeds on a format-1 build, so the store never confirms
  the head again. A failed refresh does not clear the last confirmation, so a new link from a
  peer by a key the cached log lists stays valid until that confirmation is 60 s old
  (`ADMIT_FRESHNESS`); after that, every new such link (also by keys the format-1 events list)
  is "can't check" on that build. Links it counted before stay valid, a link already judged
  invalid stays invalid, and a link this executor signs itself in the write call needs no
  fresh head. Format-1 events on the same page as the first later-format event are not appended
  (a page is read as a whole), so a format-1 `revoke` on that page does not reach the old build:
  it judges the links of that key by the cached log, under the rules above. Rollout rule: a person's log gets a later-format event only once the builds in
  the network read that format. Another format at seq 0, or a
  `format` that is not `coasys/<n>`, is a plain invalid event.
- That refusal trusts bytes a format-1 verifier cannot check: it cannot verify a later-format
  event, so it reads the `format` and `seq` before any signature. So whoever serves the log
  (the store) can make old builds stop signing key-log events for an identity with one fake
  event such as `{"format":"coasys/9","seq":N}`. This is a denial of service only: the fake
  event never moves the held head, never appends, and never makes the log before it invalid,
  and the old build tells the person to update. Updating ends it, as the new build checks the
  event. A `<n>` of more than 4 digits is not a later format (it is a plain invalid event), so
  the text shown to a person stays short.
- Only the words make master *n*+1, so whoever holds master *n* cannot rotate alone.
- `fold` refuses unknown fields so that no personal data enters a log by accident. `offer` and
  `coSig` are opaque to `fold`.
- Revocation burns a key for good. Rule K8 refuses a key that the log ever held, revoked or
  not, so a revoked key can never return to this identity. A host that requires one key per
  identity (section 14) also refuses it in every other log, so it can never speak for another
  identity there either.
- The match code (6 base32 characters, 30 bits) is for a person comparing two screens, not an
  authentication against grinding: someone who could claim an offer could try device keys
  offline until one shows the code the person expects. What keeps a stranger's key out of a
  link is the offer secret, which only the offer string or the sealed ticket carries, the
  single claim an offer takes, and, for a scanned device string, the offer bound to that
  device's key; the match code catches a claim by another device than the one in front of
  the person.
- **A browser linked by a phone's page** ("link this browser") shows its device string as a link,
  `https://coasys.id/d#<device string>`. The page that scans it holds the master key, so it asks
  the person to type the code the other screen shows, and never shows a code itself: whoever
  forwarded the QR code must also get the person to type a code. One typed code per scan, within
  180 seconds. The asking browser cannot know the code before the scan (the phone draws the
  offer id after it) and can change nothing in it afterwards; the host never sees `r`, so it
  cannot compute the code. The page refuses a device string that does not say `kind: "sign-in"`. One attack stays: an attacker who talks to the person live can pass on
  both the QR code and the code. So the computer's page names the identity it is about to join
  before it shows the code.
- **The device string commits to its codes.** An attacker who replaces the QR code on its way,
  and has read the real one, needs the real device to show the code the holder expects. Without
  more it could try offers of its own identity until one gives that code (2^30 hashes, seconds).
  So the device string's `commit` ends a hash chain of 16 steps
  (`x -> sha256("coasys:code-step" ‖ x)`) over 32 random bytes that stay on the device. The claim
  on an offer carries the next step (`reveal`), a new one for each offer, and the match code
  covers it. The sender of an offer learns the step only after the device claimed, and the next
  step does not follow from it. The holder refuses a claim whose `reveal` does not lead to the
  scanned `commit`, so a claimant cannot choose its step after it saw the offer. This holds for
  every device that shows a device string: a computer, a phone and a browser. An offer string (the
  device scans the holder's code) has no such step.
- **The device string says what shows it** (`kind`: `device` or `sign-in`), and the match code
  covers it. The holder opens an offer of kind `sign-in` for a sign-in string and never another
  one, whether the string is scanned as a link or bare. If another party changes `kind` on its
  way, the two screens show different codes, and a page refuses a ticket whose offer is of another
  kind. A link around a string that says `device` is refused: an app shows the bare string.
  `kind` is the word of what shows the string, so a hostile page can write `device`. No format
  can stop this: a page and an app can make the same bytes. The person is the only check. So for a
  `device` string the holder's screen must say, before the person confirms, that the new device
  can act as the person, and that a code on a web page does not come from the app. It must not
  preselect "keep my master key". For a `sign-in` string it says that the browser can sign
  the person in on web pages only.
- **A sign-in key never holds the master key.** The log rule refuses it whatever its claim says
  (`link::life_may_keep_master`). A holder and the host refuse a claim that says `canKeepMaster`
  on an offer of kind `sign-in`. No rotation, push or answered request sends it the master key.
- The master key signs the sign-in mark: the holder's offer is of kind `sign-in`, and a host
  refuses the `add` of a key without the mark for it. An executor refuses a native login, and so
  the operator role, to a marked key: that is a rule of the host, not part of what the sign-in key
  is called or may prove. No verifier counts a link or a record under it as the
  person's. Only `canKeepMaster` in the claim, which the key's co-signature in the `add` covers,
  sets apart a standing key that may be sent the master key.
- The core reads no clock. Expiries are compared with the caller's trusted time.
- A generic DID Core verifier ignores `coasys:bot`. Bot keys sit outside `authentication` and
  `assertionMethod`, so such a verifier never takes a bot's signature as the person's.
- A `src` fetched from untrusted data is a request to an address someone else chose. A
  resolver on a server limits it (HTTPS only, public addresses only, no redirect to another
  host).
- A key lookup (section 13, "Key lookup") is a hint, never proof. A host that answers "this
  signing key belongs to `did:scid:coasys:1:<scid>`" may be wrong or hostile. A resolver that
  uses the answer resolves that DID's log and accepts the answer only when the log lists the
  key.
- A log listing a key does not prove that the key's holder agreed. An `incept` carries a
  signature by every key it lists (rule K4), so replay proves their consent. An `add` is
  signed by the master key only: its `coSig` covers the claim, which holds the offer secret and
  a private hint that never enter the log, so replay cannot check it (`fold` does not read it,
  section 3). Only the host that admitted the `add` checked the claim (section 14). So a
  controller can write a log that replays correctly and lists another person's device key. A
  resolver therefore takes a key lookup only from a host whose admission it trusts (one that
  checks each claim and holds every key in one log), and confirms the answer against the log.
  For the same reason, a verifier that maps a signing key to a person reads that person's log
  from such a host: a log fetched from any other `src` can show the person's keys, but does not
  prove that a key it lists speaks for that person.

## 12. Test vectors

| File | Holds |
|---|---|
| `log.json` | a valid log with every op and every key life: events, SCID, DID, hashes, the folded state, `key_valid_at` for every key and seq |
| `fold.json` | one invalid log per rule with the pinned error `{code, reason, format}`; in `textCases` the events are JSON text (a duplicate member name, P6) |
| `proofs.json` | every proof of `log.json` with its proof config, config hash, signing input and event hash; a tampered body, a wrong key, another domain |
| `commitment.json` | entropy, words, seed, masters 0–3 with path, key, salt and commitment, and the recovery public key |
| `pow.json` | proofs at 8, 12 and 16 bits for the SCID of `log.json`, with their hashes |
| `domains.json` | the registry and the labels; one domain-field signature per domain, which verifies only under its own domain; the refused names |
| `link.json` | device linking: the offer commit, the claim and offer signing bytes, the match code, the offer and device strings, and the `add` events that spend a claim |
| `document.json` | the log of `log.json` with a fixed `alsoKnownAs`, the DID document and metadata at the head and after every seq, and a version past the head refused (`VersionPastHead`) |
| `devices.json` | section 17: a pre-join address and its hash input, an inbox payload and its signing bytes, an HPKE seal with fixed keys and RNG stream, a pre-join read, a private record sealed to two device keys and a recovery key (not to the log's bot key) with its AAD, its signing bytes, the recovery key's attestation bytes and a store receipt with its envelope hash input and signing bytes, and a request body |

The vectors are regenerated by
`AD4M_IDENTITY_WRITE_VECTORS=1 cargo test -p ad4m-identity-core --all-features --test vectors_fresh`;
a changed hash in `log.json` or `proofs.json` is a format change.

# Part B — Host profile (normative for hosts)

A host stores logs and answers resolution requests. A host that serves logs over HTTPS follows
section 13. A host may also answer key lookups (section 13, "Key lookup"). Everything else it
offers (appending, signed heads, feeds) is outside this profile.

## 13. Retrieval over HTTPS

```
GET /v1/logs/<scid>?from=<n>
  200 application/json   LogPage
  404                    the host holds no log for <scid>
  Access-Control-Allow-Origin: *
  Cache-Control: public, max-age=31536000, immutable   a full page that ends below the head
  Cache-Control: public, max-age=10                    the page that holds the head
```

- `LogPage` is a JSON object with at least these members:
  - `events`: at most 256 events from seq `n`, in seq order, each exactly as appended. A `from`
    past the head gives an empty `events`.
  - `head`: the host's head `{scid, seq, hash, …}`. A host may sign it (the Coasys identity
    store signs it under `coasys:head` with `time`, `store` and `sig`); a resolver that does
    not trust the host's key reads it only as a hint of how far to page. A signed head proves
    authenticity, not freshness: its `time` is when the host stored that head, not when it was
    read, so a host (or anyone replaying its answer) can serve an older signed head, and with
    the prefix of the log it covers it verifies as well as the current one. A reader that
    trusts the key learns that the host held at least that log, never that the log ends there;
    it reads over an authenticated channel (HTTPS) and never takes a head below one it holds. A
    signed head below the reader's, over the event the reader holds at that seq, shows the host
    behind (restored from a backup, or not caught up), not a fork (section 8, step 3).
  - `appendedAt`: one unix time per event, when the host stored it. It is the host's claim
    and no part of the verifiable history.

  A host may add members; a resolver ignores members it does not know.
- A person can save the log as a file: a `LogPage` with the whole log, also above 256 events, and
  the member `keyLogFile: 1` (`ad4m-identity-core/src/key_log_file.rs`). A reader folds its events as
  in section 8 and trusts nothing else in it.
- The route allows cross-origin reads, so a browser resolves with no server of its own.
- A full page (256 events) that ends below the head never changes, because a host never
  replaces a stored event: it may be cached as immutable. The page that holds the head changes
  with every append and is cached briefly.

### Key lookup (optional)

A device signs as its `did:key`. A reader that holds only that key finds the person through a
host's key index:

```
GET /v1/keys/<signing multikey>?wait=<0..8>
  200 application/json   { did, keyId, … }   the DID whose log lists the key, and its id there
  404                    the host knows no log that lists the key
```

- The answer is a hint (section 11). A resolver asks only a host whose admission it trusts,
  and confirms the answer against the named DID's log.
- A host that requires one key per identity (section 14) gives one answer per key. A host that
  does not may know several logs for one key, and then answers none (`404`), so a lookup never
  picks between identities.
- `wait` holds the request open up to that many seconds for a key that is not listed yet, so a
  device that just claimed an offer learns its identity as soon as the `add` lands.

## 14. Admission (host policy)

Which logs and events a host accepts is host policy. A verifier never checks it, and a host may
choose otherwise without breaking verification. A host re-runs `fold` on every append. The
Coasys identity store adds these checks:

- **One key per identity.** A host may require that a signing key appears in at most one log
  it holds (rule K8 already holds within one log). Revoked keys count: a log that ever listed
  the key keeps it, so a revoked key can never enter another log on that host.
- **Signers valid at the head.** The store takes an agent record only when its signing key is
  valid at the head of the log it holds when the record arrives (section 10, anchors).
- **Forks by the current master freeze.** An append whose event sits at a seq the store holds,
  differs from the stored event and replays on the events before it is a fork (section 11).
  The store keeps a fork as evidence with the competing event, one per signing master (a
  further competing event by a master that already has a recorded fork is answered with that
  fork), answers it with the fork, and serves the log it held. The identity is frozen only
  while the competing event's signing master is the current master at the head of the held
  log; a competing `rotate` is signed by the master it names, so it freezes once the held log
  rotates onto that master, until a further `rotate`. A fork signed by a master the held
  log has rotated away from (at the fork's seq or later) freezes nothing: rotation is the remedy
  for a stolen master, and a retired master must not be able to lock the identity out. While
  frozen the store takes no signed request and one kind of append only: a `rotate`, which the
  committed next key signs (a holder of the current master alone cannot). Once it is appended
  the competing event's signer is no longer current, so the freeze ends by the same rule. The
  store derives the freeze from the recorded fork and the held log; it stores no flag. Against
  someone who holds the 12 words (the recovery secret, and so the committed next key) a freeze
  lasts only until they append that `rotate` themselves; this is inherent to pre-rotation, where
  whoever holds the next key is the owner as far as the log can tell.
- **A refused rotation spends its master.** A `rotate` that another event beat to its seq is such
  a fork, by master *n*+1. A wallet that sent a `rotate` which the log does not hold (refused, or
  its answer lost) must not rotate to *n*+1 alone after it: it sends two `rotate`s in one append,
  to *n*+1 and on to *n*+2. Else anyone who holds master *n* can freeze the identity with one event
  at the moment the owner rotates.
  A second device with the same 12 words does not know about a refused `rotate` of the first. When
  it rotates to that spent master, the identity is frozen until one more `rotate`. To prevent this,
  the store would have to tell a client which masters are spent; it does not yet.
- **Length cap.** The store holds at most 16 384 events per log (seqs 0 to 16 383), the most
  the executor's resolver reads (64 pages of 256 events, section 13), and refuses an append
  whose last event would lie past it (`400 log-full`). A log that reaches the cap can take no
  further event, a `rotate` included.
- **Per-log budget.** Events differ a hundredfold in the state they add (an `incept` may list
  any number of keys within the event size limit), so the length cap does not bound
  what a log costs a host to hold or replay. The budget (default 16 MiB, configurable; a log
  of 16 384 rotations takes under 7 MB) has two bounds on the replayed state of the log in
  memory: its live part, the state without the records of keys revoked at the head (device
  keys revoked, masters rotated out by a `rotate`), may take at most the budget, and the whole
  state, revoked keys included, at most twice it. The store refuses an append after which
  either bound would be passed, and stores none of the append's events (`400 log-too-large`).
  A log that reaches the budget may still take an event small enough to fit. Revoking keys
  frees the live part: someone holding a stolen master can pad the live part to the budget,
  and once the owner revokes the keys that padded it (a `rotate` that unlinks them does not free the live part: an unlinked record stays in it), the owner appends again, up
  to the whole bound. A log stolen and padded twice can reach the whole bound and then takes
  no event but a `rotate`. A `rotate` is never refused by the budget: an append whose events are
  all `rotate`s is not measured. Rotation is the recovery from a stolen master, and someone
  holding the current master could otherwise pad the log up to the budget and lock the
  owner's `rotate` out. A `rotate` adds one master key to the state, and the length cap
  bounds how many there are. An append with any other event is measured, a `rotate` in it
  included, so a wallet sends a recovery `rotate` on its own.
- **Replay of stored events.** A host checks every event in full (`fold`, every proof) before
  it stores it. When it replays a log from its own storage, it may leave out checks that only
  refuse an event: the proofs' signatures (which proofs an event carries is still checked), the
  duplicate-key checks (a signing key, a master on `rotate`: K8; an `enc`: K9) and the
  small-order check of K9. A stored event passed them when the host took it, or was taken
  before the host applied the check, and the log must stay readable to its owner. Every other
  rule runs, the key encodings (section 2) included, and the state is the same. This trusts the
  host's own storage only; events from anyone else are always checked in full.
- **Signed before read.** Before it replays a stored log for an append, the store checks the
  first event's proof against the key that signs at its seq, from its key index at the head
  (the master current there; for a `rotate`, the key the stored next-key commitment names).
  Someone without a master key of the log cannot make the store replay it.
- **A vouching note for a new log**, below, or a proof of work when the host does not require
  a note.

### Vouching notes

A vouching note says that a service checked an email address for one identity:
`{ did, method: "email", time, voucher: "did:key:<multikey>", sig }`. `sig` is an Ed25519
signature of `JCS({did, method, time, voucher})` in the signing domain `coasys:vouch`, by the
key `voucher` names. A note verifies for a log when `did` is the log's `did:scid` and `voucher`
is a key the host trusts.

A client that holds a one-use token from the vouching service sends it as `vouch` with event #0
(`AppendRequest`), and never together with `pow` (`400 vouch-and-pow`). The host redeems the
token with the service (`POST /redeem {token, did}`, bound to the log's DID), checks the note,
and stores it beside the log in the same commit; it spends the token only for an append that
would otherwise be taken. A token the service refuses is `403 vouch`; a service that is down, or
answers a note that does not verify, is `503 vouch-unavailable`. A host trusts the service's
key from its configuration, or fetches it from the service (`GET /key`).

A host may require a note for every new log: without a `vouch`, a new log is `403
vouch-required`, a proof of work included. `POST /notes/{scid} {token}`, signed by a device key
without the bot or the sign-in mark valid at the head or by the current master, attaches a note to a log the
host holds (`201` and the note; `409 already-vouched` when the log has one, checked before the
token is redeemed). A log page that holds the head carries `note` and `vouched` (true when the
note verifies under a trusted key); a page below the head carries neither, since pages below
the head are cached for good.

### Proof of work for a log with no vouching note

A 16-byte `nonce` such that `sha256("coasys:pow" ‖ scid ‖ nonce)` has at least `bits` leading
zero bits, with `scid` as its UTF-8 text. On the wire: `{ "nonce": base58btc(16 bytes), "bits" }`;
the store checks against its own `bits` (or `previousBits` for 10 minutes after a change),
never the proof's. The proof binds to the SCID, which covers master #0, the commitment and every
listed key, so one proof admits one log.

# Part C — Wallet profile (informative)

A verifier needs none of this part. It fixes how Coasys wallets make keys and what the rest
of the system signs, so that wallets and apps interoperate.

## 15. The words and master keys

- 12 BIP-39 English words (128 bits of entropy); the BIP-39 seed with an empty passphrase.
- Master key *n*: SLIP-0010 Ed25519 at the hardened path `m/7133'/0'/n'` (provisional until
  this spec is accepted).
- `salt_n = HKDF-SHA256(ikm = seed, salt = "coasys/1", info = "next-salt/" ‖ n)[0..16]`, with *n*
  in decimal ASCII (`next-salt/1`).
- #0 commits to master 1 with `salt_1`; the rotation to master *n* reveals master *n* and
  `salt_n` and commits to master *n*+1 with `salt_{n+1}`. The words alone reproduce every
  commitment; no device stores the next key or its salt.
- The private record's recovery key: `HKDF-SHA256(ikm = seed, salt = "coasys/1", info =
  "record-recovery")`, 32 bytes, as an X25519 secret, so the words alone recover the private
  record.
- Device keys and their X25519 keys come from random bytes, never from the words.

## 16. Other signing domains

Every domain other than `coasys:kel` (section 7) signs `JCS(value + {"domain": domain})` with
Ed25519 (the value is an object without a `domain` member). The registry is
`ad4m_identity_core::domain::SIGNING_DOMAINS`:
`coasys:kel`, `coasys:link`, `coasys:agent-record`, `coasys:store-request`, `coasys:head`,
`coasys:vouch`, `coasys:offer`, `coasys:claim`, `coasys:inbox`, `coasys:inbox-read`,
`coasys:private-record`, `coasys:holder-fact`, `coasys:recovery-key`, `coasys:record-receipt`,
`coasys:session`, `coasys:account`, `coasys:room-key`, `coasys:vrc`, `coasys:recover-approval`
(format 2, section 5: the approval of a guardian), `coasys:guardians-key` (format 2: the
attestation of the record's guardians key). These labels enter a hash or a key
derivation and are never signing domains; every signing API refuses them: `coasys:pow`,
`coasys:pair-id:1`, `coasys:pair-key:1`, `coasys:match`, `coasys:code-step`, `coasys:wrap:1`, `coasys:auth:1`,
`coasys:record`, `coasys:inbox-address`. Two signing domains also serve as a hash or `info`
prefix: `coasys:offer` (the offer commit) and `coasys:inbox` (the inbox seal, section 17).

**Relationship credential (`coasys:vrc`).** A relationship credential (VRC) says that two
identities, each by one device key, agreed on a context. The signed value is
`{a, b, context, issuedMs, nonce, keyA, keyB, kelA, kelB}`: `a` is the lower of the two DIDs (by
byte order), `context` is 1 to 128 bytes, `nonce` is 16 random bytes in base58btc, `keyA` and
`keyB` are device key ids, and `kelA` and `kelB` are event hashes of the heads of the two logs
that each end signed at (a log has no clock; the head is the anchor). Both ends sign the same
value and the same nonce. The VRC is the value, the two proofs and `id`, the hash of the signing
bytes. A checker reads both logs and refuses unless, for each end: the anchor is an event of the
log; the key is listed at the anchor and neither unlinked nor revoked there; the key is not revoked
later, except by a revoke whose `since` (ms) is after `issuedMs`; and the signature is valid. A
revoke without `since` ends every VRC of the key. `issuedMs` is set by the signers, so a key that
an attacker holds can date a VRC before the `since` of its revoke, but only with an anchor from
before that revoke. `issuedMs` may be at most five minutes after the checker's time.

## 17. The device inbox, the private record and the request box

Messages between a person's own devices, kept by a host beside the log and never in it. A host
keeps only ciphertext and the outer fields named here, except a request body, which is signed
and unencrypted; every receiver checks the inner signature against its own copy of the log.

**Seals.** One construction for every sealed value: HPKE (RFC 9180) base mode, single shot,
DHKEM(X25519, HKDF-SHA256), HKDF-SHA256, ChaCha20-Poly1305, empty AAD. A sealed text is
`base64url(enc ‖ ciphertext)` without padding (32-byte encapsulated key, then the ciphertext
with its 16-byte tag). The recipient is an X25519 key: a device key's `enc` in the log (for a
desktop computer whose custody service may keep the master key, an X25519 key the custody service
makes for that link, never one an earlier key of the log held (K9); for any other executor's key, the Montgomery form of its Ed25519 key), or the recovery key
(section 15). A sender refuses a recipient that is not an encryption key of section 2: HPKE
binds the recipient's bytes, so its holder could not open a seal to another encoding of it.

**Inbox addresses.** Before a device joins, its device string gives the pre-join address
`base58btc(sha256(JCS({"domain": "coasys:inbox-address", "r": r, "sign": sign})))` (raw digest), written
`pre:<address>`; after, the device's key id: `<scid>/<keyId>`. A key with the bot or the sign-in mark has no
inbox. The device string's `r` (16 random bytes) is the secret that the QR code carries from the
device to the holder that scans it: it enters the pre-join seal (below) and, on this path, the match code
both devices show (`match_input` adds the string's `"kind"`, `"r"` and the claim's `"reveal"`, section 11; vector
`link.json` `matchDeviceString`), and a
device never sends it to a host.

**Inbox payloads.** The plaintext of a message is `JCS(InboxPayload)`:

```
InboxPayload { to, body, sentAt, by: {keyId, kelSeq, kelHash}, sig }
body = { type: "offer-ticket", store, scid, offerId, s, signedOffer }
     | { type: "master", did, index, secret }          // secret: base58btc of the 32-byte Ed25519 secret
sig  = a master key over signing_bytes("coasys:inbox", {to, body, sentAt, by})
```

It is sealed to the receiving key with `info = "coasys:inbox" ‖ 0x00 ‖ address` (the address
text above) for a joined inbox, and `info = "coasys:inbox" ‖ 0x00 ‖ "pre:" address ‖ 0x00 ‖ r`
for a pre-join inbox, so a message sealed for one inbox does not open at another, and only a
sender that has the device string's `r` (the holder that scanned it, not the host nor anyone who
saw only the address or the device key) makes a pre-join message that opens. The receiver accepts
it only when `to` is its own signing key; `by.keyId` names a master key of the identity that is
valid at `by.kelSeq`, a position its log holds with hash `by.kelHash`; and the signature
verifies. An offer ticket's `signedOffer` must verify against the log at the head, name the
ticket's offer, be signed by the same master key, be bound to `to`, and commit to `s`. A
`master` body's `secret` must be the key `masters[index]` of the log of `did`; when `index` is
not the current master the message is stale: the device acknowledges it and drops it. A payload
has no single-use mark, so a host can deliver an exact copy again and, while its master is
current and `sentAt` is recent enough, the copy passes these checks: a device acts on a message
idempotently. A payload signed at a `by.kelSeq` past the receiver's log head cannot be judged
yet (the receiver's copy of the log is behind): the receiver leaves the message in the inbox,
reads the log again and judges it then. This holds until the payload's time to live ends.

Each body kind has a time to live: 86 400 s (24 hours) for `master`, the one secret the inbox
carries that does not expire by itself, and 30 days for `offer-ticket`. A sender writes the
message with that `ttl` (below), and the receiver refuses a payload whose `sentAt` plus its
kind's time to live is before its own clock, whatever the host kept.

**Pre-join reads.** A device whose key is in no log yet reads its pre-join inbox with
`PreInboxAuth { address, sign, store, method, path, nonce, expires, sig }`, `sig` by `sign`
over `signing_bytes("coasys:inbox-read", every field but sig)`. It carries no `r`, so a host
cannot check that `address` is the pre-join address of `sign`: it keeps each pre-join message
under the key its writer's offer is bound to (`bind.sign`) and serves and acknowledges to a
reader only the messages bound to the reader's `sign`. `store` is the `did:key` of the host's store key, as in a signed store
request: a host refuses a read signed for another store (`403 store`), so a read cannot be
replayed to a second host. A host checks the store, the method, the path (without the query),
`expires` (at most 5 minutes ahead) and that the nonce is new.

**Spent nonces.** A signed store request or pre-join read whose checks pass, the nonce's included,
spends its nonce, whatever the host then answers: a write refused for room, rate or version, an
acknowledgement of a message that is not there (`404`). The refused request changes nothing else,
and a host refuses the same nonce for 10 minutes (`403 signer`), so a client signs again to retry.

**Inbox reads.** A host answers a read with messages in a rising `seq` order after the
`after` cursor (query, not signed), within a 4 MiB serialized page and with at least one
message. The reader acknowledges what it handled and continues from the last `seq` until a page
is empty.

**Inbox room.** A host keeps sealed texts of at most 8 KiB that are base64url without padding
and decode to more than 48 bytes (the encapsulated key and the tag), `400` otherwise. A write is `{sealed, ttl?}` (a
pre-join write adds `bind`), `ttl` in whole seconds, at least 1 (`400`). A joined inbox holds at
most 16 messages, each for `ttl` and at most 30 days (30 days with no `ttl`). A pre-join message
lives until its offer leaves `open` (at most 5 minutes), or for a shorter `ttl`. A pre-join address holds at most 2 messages per writing identity, and one offer backs
at most 2 pre-join messages over every address. The room at an address is counted per identity
because any identity with an open offer bound to the device key may write there: the holder
that scanned the device string delivers its ticket while its offer is open, whatever another
identity that learned the string writes (such a write does not open without `r`). The
room is counted per offer as well because an offer binds only the device key `sign`, while the
address also depends on `r`, which the host never sees: one offer could otherwise back 2 messages at each of many
addresses. An identity holds at most 5 open offers, so it holds at most 10 pre-join messages
(80 KiB) at a time over every address; one address holds 2 per identity with an open offer
bound to its key.

**The private details record.** `SealedRecord { version, wrapped, keyHash, recoveryKey?,
recoveryAttestation?, guardiansKey?, guardiansAttestation?, nonce, ciphertext, signer, sig }`
(`guardiansKey` and `guardiansAttestation`: format 2, below). The record (`PrivateRecord { devices, wordsCheckedAt, pendingRevocations,
safeguards, credentials?, guardianShares? }`, no other field: person settings stay per device; `credentials` is the
list of the person's relationship credentials, each as `domain "coasys:vrc"` defines it, with no two of one `id`; `guardianShares` is the shares of other identities' guardians keys that this identity holds as a guardian; each is left out while empty) is encrypted with
XChaCha20-Poly1305 under a fresh 32-byte record key for every version, nonce 24 bytes
(base58btc), `aad = JCS({"scid": scid, "version": version, "recoveryKey": recoveryKey or
null, "keyHash": keyHash})`, ciphertext in base64url. `keyHash` is the hash (section 4) of the
32-byte record key: a reader refuses a wrap that holds any other key, so a writer cannot wrap
different keys to different readers and give them different plaintexts under one envelope (the
cipher's tag does not commit to its key). The writer signs the whole envelope: `signer` is its key id,
a device key without the bot or the sign-in mark valid at the head or the current master, and `sig` (base58btc
multibase) is that key over `signing_bytes("coasys:private-record", {scid, version, wrapped,
keyHash, recoveryKey, recoveryAttestation, nonce, ciphertext, signer})`, an absent `recoveryKey` or
`recoveryAttestation` as `null`. A host checks the signature against the log at its head before
it keeps a write: anyone can seal to the log's public keys, so an unsigned or wrongly signed
envelope, or one by a key revoked, rotated out or with either mark, is refused. A host also
refuses an envelope with no reader (no wrap and no recovery key), a ciphertext of 16 bytes or
less, a wrap that does not decode to 80 bytes (32-byte key, 32-byte record key, 16-byte tag), a
reader's key (the recovery key included) that is also the `enc` of another key the log has ever
held, standing or ended (the holder of that key could open the record), and
one whose canonical JSON exceeds the 64 KiB event limit: a record with many devices can be
too large to seal (`too-large`).

When a host keeps a write it signs a receipt with its store key, the key that signs its heads:
`RecordReceipt { scid, version, envelope, seq, kelHash, time, store, sig }`, where `envelope` is the hash
(section 4) of `JCS({scid, version, wrapped, keyHash, recoveryKey, recoveryAttestation, nonce,
ciphertext, signer, sig})` (the signed envelope with its signature), `seq` is the log's head
the host checked the write against, `kelHash` is the hash of the log's event at `seq`, `time` is the host's clock when it accepted the write (unix
seconds), `store` is the `did:key` of the store key, and `sig` (base58btc multibase) is that key
over `signing_bytes("coasys:record-receipt", {scid, version, envelope, seq, kelHash, time, store})`. The host keeps the receipt beside the record, answers a write with
`{version, receipt}` and a read with `{record, receipt}`. A reader checks, before it uses any
field, that the receipt names this identity, the record's version and this envelope, that a
store key it trusts for heads signed it, that its log has reached `seq` (else it reads
the log first) and that its log's event at `seq` has the hash `kelHash` (else the store admitted
the write on another branch of the log, and the reader refuses it); then that the envelope's `signer` was a device key without the bot or the sign-in mark or the
master key valid at `seq`, and signed it, and that no `revoke` of a writing device key names a
`since` (K17, in ms) with `floor(since / 1000) <= time`: from `since` on the person does not
trust the key, so what the host accepted from it then does not count. A `revoke` that omits
`since` adds nothing here, and a master key has none. So a record a device wrote before its revocation, or
the old master before a rotation, still opens for every reader the record is wrapped to; a key
revoked at or before `seq` does not count. A new write is always checked at the head, so a
revoked key cannot write again by naming an old seq: the host names the seq. The receipt is a
statement by the store about when it admitted a record that is not in the log, so it extends
the trust a reader already gives the store for heads: a dishonest trusted store could sign an
older `seq` and `time` for a fresh envelope signed by a key revoked since. A reader limits this
with the highest receipt `seq` it has accepted for the record: when the `signer` is not a writer
at the reader's head (revoked, unlinked, replaced, or a rotated master) and the receipt's `seq`
is below that mark, the reader refuses the record. A reader with no mark, or with a mark at or
below the signed `seq`, cannot tell such a receipt from a true one.

The recovery key needs the master's authority, since a device key can sign an envelope:
`recoveryAttestation = {keyId, n, sig}` is present exactly when `recoveryKey` is, and `sig` is master
key `keyId` over `signing_bytes("coasys:recovery-key", {scid, recoveryKey, keyId, n})`. `n` is the
master's counter: each new attestation by one master takes a higher `n` than the last (the first
is 1). A reader keeps the highest `n` it has accepted per identity and master, and refuses a record
whose attestation by that master has a lower one, so a host cannot put an earlier recovery key of
the same master back. A copy of an attestation keeps its `n`. A recovery
key counts only while `keyId` is the log's current master and the signature verifies. A host
refuses a write whose attestation does not (`400 attestation`). A device-signed write copies the
stored record's counting recovery key and attestation unchanged, or carries none when the stored
record names none (`400 recovery-key`). Only a master-signed write installs, replaces or drops
it, so a device can neither put back a key the master replaced nor take the key out. After a
rotation the old master's attestation no longer counts. Until the new master attests the key
again, a host refuses a write that carries the old attestation and a device-signed write that
leaves the key out, so no device-signed write passes, and a device writer refuses to write
rather than send one. A reader still opens a record written before the
rotation (its receipt names a seq where the writer was valid), but does not trust its recovery
key. A reader refuses outright a record whose attestation no master of the log signed. So a
rotation is followed promptly by a master-signed write that attests the recovery key with the
new master and rewraps the record to the log's readers at the new head; until then the words
still open the stored record, and a device write waits on the new master's attestation. A
revocation published while the pair is stale stands all the same; only the record rewrite
after it is refused until the re-attestation. The re-attesting master-signed write carries the
recovery pair only: it marks no device as holding the master key, since custody is asserted
only by the operation that keeps the key, never by an earlier unlock — a vault unlock's signer
outlives the kept slot it was taken from, so a mark written from it could re-advertise a copy
a removal on the shared vault already took. The record
key is sealed (above) with `info = "coasys:record" ‖ 0x00 ‖ scid` to the `enc` key of every
device key valid at the head without the bot mark, a linked browser's among them: it reads the
record and never writes it (`wrapped[keyId]`), to `recoveryKey` when
set (`wrapped["recovery"]`) and to `guardiansKey` when set (`wrapped["guardians"]`). A writer reads the `enc` keys from the log. A later version is not
sealed to a device key the log has revoked. It is still sealed to the recovery key when one
counts. `version` rises by one with each write (a host refuses any
other than the stored version plus one; with no record stored the version is 0, so the first write
is version 1; a write of the envelope the host already holds, a retry after a lost response, is
answered `200` with the stored receipt); a reader refuses a version lower than one it has read. A host can serve back an
older version with its valid receipt, so the high-water marks are the reader's own state: per
identity a reader keeps a `Seen`: the highest version and receipt `seq` it has accepted, the
highest attestation `n` per master, and the highest holder fact `n` per device key (below).
`open_record`, and `decrypt_record` for a record key unwrapped elsewhere, take it: they refuse a
lower version, a lower `n` of the same master, a writer the log's head no longer lets write under
a receipt `seq` below the accepted one, and a record whose entry holds a verified holder fact with
an `n` below that device's mark, and they raise the marks only when the record opens. Only a fact
that its entry's own device key signed raises a mark or is refused as old. The core functions
store none: the client library keeps each identity's `Seen` in its vault and writes over no record
that falls below the marks, a refused writer's included. Of a refused writer's record, which is not
opened, only the envelope's marks (version, receipt `seq` and attestation) are checked. A record
write also refuses a log that does not hold what the app used the master key at or signed with it
(below, "The holder's side"): such a log could seal the record key to a device revoked since.
The check runs after the write's last read and right before the put, so a revoke that another
flow of the app makes while the write waits is not missed. One signed event does not stop the write: a `rotate` that ends no key and is the next event after
the log's head. A record sealed on that log reaches the same devices. A receipt past the head of
the log read makes the library read the log once more before it judges the writer. The client
also raises the marks from its own write, to the version, the receipt `seq`, the attestation `n`
and the holder facts, so a receipt backdated under that `seq` is refused with no read in between.
It does so only when the answer proves the write: it names the version written, and its receipt
passes the reader's checks above for the envelope written (the answer to `identity.recordPut`
carries the envelope's `sig`). Any other answer is an error and raises no mark.

When a `since` refuses the newest version's writer (one at or before its receipt's `time`), no
reader uses it. A writer still writes the version after it: the host keeps only the newest
version and takes only that one plus one, so the record would take no write again. The writer
builds that version on content it trusts and takes nothing from the refused one. A writer that
keeps no record content starts from an empty record that lists its own device, and carries the
recovery key and attestation that count (a device-signed write must copy them). With no record
stored, such a writer starts the first version in the same way, from a record that lists its own
device. A device key that has no id in the log gets no entry. When the refused version's
recovery pair is also stale after a rotation, only the distrusted writer vouches for its key: no
writer attests it, and the writer follows that version only with a master-signed write that
brings the recovery key from the words.

**The guardians key (format 2).** A person with guardians (section 5) can have the whole record
back after a social recovery, not only the log. For this the owner makes a fresh X25519 key pair
when it sets the guardians. The public half is the record's `guardiansKey`, and the record key is
also sealed to it (`wrapped["guardians"]`). The secret half is never stored whole: it is split
with Shamir's secret sharing over GF(2^8) into one share for each guardian, of which the
policy's `threshold` rebuild it. A share is 33 bytes (the share's index, then 32 value bytes). The
owner seals each share to the `enc` keys of the guardian's device keys: a random 32-byte key
sealed as an HPKE record key (label: the guardian's scid), and the share under that key with
XChaCha20-Poly1305, with the header `{owner, guardian, label, policyHash, threshold}` as
associated data. The header binds the share to the policy hash the log commits to: a share for
another policy is refused. The guardian keeps its share in its own private record
(`guardianShares`). A policy that changes makes a new key and new shares.

`guardiansAttestation` has the form of `recoveryAttestation` with the signing domain
`coasys:guardians-key` over `{scid, guardiansKey, keyId, n}`, and a counter of its own, so an
attestation of one key never counts for the other. All the rules of the recovery key apply to
the guardians key: it counts only with the current master's attestation (`400 attestation`); a
device-signed write copies the stored pair unchanged (`400 guardians-key`); only a master-signed
write installs, replaces or drops it; after a rotation the old attestation no longer counts, and
the next master-signed write attests the key again. A host checks that `wrapped` holds `"guardians"`
exactly when `guardiansKey` is set. A record with no guardians key has the same bytes (and the
same associated data and signing bytes) as in format 1: the two members are present only when
set.

After a `recover` has landed, the new device uses the shares that the guardians that approved
gave with their approvals (each guardian seals its share to a fresh share key that the new
device made for the recovery, showed in the ask next to the nonce, and keeps in memory),
rebuilds the guardians key from the threshold of them and opens the old
record through it. The old attestation of the guardians key is stale by then, which the opening
does not need. The new device then writes the record again, signed by the new master: sealed
to the log's readers and to the recovery key of the new 12 words, with no guardians key. The
`recover` has revealed the policy and cleared the log's `guard`, so the old key and its shares
serve no later recovery; the owner sets guardians again for a new key. This write comes before
any restore or enrolment write, which would replace the stored record. Guardians of a threshold
who complete a `recover` can read the record: this is the cost of recovering the record.

A device entry's `holdsMaster` is `false`, `"offered"` or `true`; with `true` it carries
`masterIndex`, the index *n* of the master key the device's
vault keeps, written by the device (or the flow that put the key there), and `vault`, the id of
the physical vault that keeps the key. A vault id is 16 random bytes in base58btc. The vault
draws it the first time an identity asks and keeps it, one per identity, for every device key,
app and process that uses that vault. A forget of the master key keeps the id; it goes only
with the vault. Two apps on one shared vault are two device keys and one copy: their entries
name the same vault id. An entry with `false` or `"offered"` carries no `vault`. When a device
marks index *n* on vault V, every other `true` entry that names V with a lower index or no
index moves to *n*, because V keeps one master key. The vault keeps a
custody note per identity and device key. The note is a stack of layers: each operation puts
one layer on top and keeps the note below it (`restores`). Each layer carries a random 16-byte
token. An operation changes or removes only its own layer, found by its token, with a
compare-and-swap on the whole note. It never puts back or removes a layer that another
operation wrote, even one with the same index and epoch (a removal also takes out what earlier
removals owed other devices; see the removal below). There are three kinds of layer:

- `MarkOwed {index, epoch, token, acquired: false}` is an intent. The device reads the vault's
  custody epoch, writes the intent, and only then stores or promotes the key. An intent proves
  nothing: the store can fail, or another app on the same vault can install the key. After a
  store or promote that answered an error, the operation removes its intent only when the vault
  does not keep the key of that index.
- `MarkOwed {…, acquired: true}` is a receipt. The operation writes it only when its own store
  or promote answered that it installed the key. Then it acknowledges the inbox and writes
  the mark. It clears the receipt, and the layers below it, once a mark has met it: the entry
  says `true` and, where the executor signs holder facts for the app, the device's `holderFact`
  names the same index and the same vault.
- `Released {epoch, token}` is written before a removal forgets the key and publishes `false`.
  The removal reads the custody epoch again after the release. When the epoch moved, a store
  came between: it removes the release and starts again. It writes `false` only while its
  release is still the top layer. A removal that fails removes only its own release. A
  removal that finished retires the releases below its own: every operation that can remove
  its release either removes them too or puts a receipt above them that supersedes them, so
  no reader sees them again. Thus a repeated removal keeps one release, not one per removal.
  It keeps the intents and receipts below it.

The standing of the note comes from the top layer down: open intents are passed over, and the
first release or receipt decides. A receipt defeats a release below it, and a release above it
whose epoch is not later than the receipt's intent: the store moved the custody epoch past such
a release, so its forget cannot take the new key. A device writes `holdsMaster: true` only
from a receipt for the index its vault keeps, and only while no removal of the vault is
pending (no release on the vault's own note holds the current custody epoch; see the removal
below). It writes `false` when the note stands released
or the vault keeps no key. Otherwise it leaves its holding as the record says: a key in a
shared vault without a receipt of this device can be another device's. A device repairs its
own entry only from its note: when the note is a `MarkOwed`, a later check of its custody
first takes a master key still waiting in its inbox; else, when the note stands on a receipt
for the index the vault keeps, it writes the mark (re-attesting a stale recovery pair with the
master first) and clears the note. While a removal of the vault is pending, it leaves such a
note and writes nothing. A note with open intents only (a crash before the receipt), or one that
stands on a receipt for another index, proves nothing. When it holds no intent for the index the
vault keeps, the device clears it, a removal pending or not, and goes on as with no note. An
intent for that index waits while a removal of the vault is pending. Else, when the device's own
`holderFact` says that it keeps none, the intent becomes a receipt and the device writes the
mark. Without such a fact the intent proves nothing: a device that the record lists as holding
the key on this vault carries its mark forward as with no note (below, with the same conditions
on its `holderFact`), also when the entry shows the mark already, and removes the intent only
after a write that carries its proof. When the vault refuses that proof, the device writes
nothing: it never lists a key that it keeps as `false`. A device that the record
does not list so removes the intent and writes nothing. A repair that finds the note, the
custody or the entry changed at its write writes nothing and decides again. When the entry's
`holderFact` has the same counter as the proof that the vault keeps, or a higher one, and says
otherwise, the repair makes a new proof. When the note stands released it never writes `true`; with no note it repairs
nothing, apart from a device the record already lists as holding the key on this vault (its
entry names this vault's id) and whose own `holderFact` says that it keeps a key in this vault
(of the index the vault keeps or an earlier one). Such a device re-attests a stale pair and
carries its mark to the index the vault keeps. The entry's `holdsMaster`, `vault` and
`masterIndex` alone start no repair, because any linked device can write them. A device
without that fact and without a note, or one whose note stands released, is never asked to
unlock its master for a repair. The same holds for a device that a stored record does not
list, unless its note carries a recovery key that the record lacks (the creating device, see
below). Every write of the device's
`holdsMaster`, a rotation's hand-over included, reads the custody epoch, then the note and the
vault's note, and re-reads them inside the record's version check. The record's versions order the writes: a
removal that wrote `Released` before that check makes the write fail and retry with `false`,
and one that wrote it after publishes its own `false` on a later version; a `false` never
turns back to `true` without a new receipt. An entry without
`masterIndex` (written before it existed) is read as an unknown index. A `true` entry without
`vault` (written before it existed) names no vault and proves no copy; the device's next mark
writes it.

Every writer of the record can rewrite every entry, so these members are what writers say,
not proof. A device's own word is its entry's `holderFact`: `{scid, keyId, holdsMaster,
masterIndex, vault, n, sig, masterSig}`, where `sig` (base58btc multibase) is device key `keyId` over
`signing_bytes("coasys:holder-fact", {scid, keyId, holdsMaster, masterIndex, vault, n})`,
`holdsMaster` is a boolean with `masterIndex`, `vault` (the vault id of the copy) and `masterSig` left out when it is `false`, and
`masterSig` is master `masterIndex` over the same bytes. A fact is the word of the device of
`keyId` when `scid` is this identity, `sig` verifies against that device key, and the key is
valid at the head and has neither the bot nor the sign-in mark. It says the device keeps a master key only when, besides,
`holdsMaster` is `true`, `masterIndex` names a master the log lists and `masterSig` verifies
against that master's key. A device that removed the master key still has its device key, so
`sig` alone is no proof of custody: `masterSig` is. An executor signs `sig`
(`identity.signHolderFact`) for its custody channel only: the custody service keeps the master
key, so only it says whether this device holds it. The admin credential, an app, a user and
an operator without a credential get 403. A caller that gets 403 writes no fact of its own and
goes on with its flow, so a rotation sends a device that never had one no new master key by
itself (the person can still send it one), and it counts as no copy. A phone has no executor: it signs `sig` itself with its device key.

A fact that says a device keeps a master key is proven once, where the app has that master in
hand: at creation (only while custody has not moved since the creation stored the key), when it
takes or promotes the key, in a rotation it makes (its own fact) and in a restore. The executor has no master key, so the app adds `masterSig` itself and keeps the
proven fact in its vault beside the key, only while custody has not moved since that key was
stored. When the vault refuses the fact for that and still keeps that key with no proven fact,
the app claims nothing for it: a take stops, and the record write of a creation, rotation,
restore or promote lists the device `holdsMaster: false` and signs no fact for it. Every later
write that leaves the claim as it is carries that fact unchanged, with the same `n`, `sig` and
`masterSig`: no such write signs about custody or unlocks the master key. A
write whose proven fact is older than a fact of the device in the record that says it keeps
none, or another master, writes nothing. The vault keeps one proven fact, so a repair of a
device's mark uses it only when it names that device and is no older than a fact of the device
that the app has seen in the record; else the repair proves a new one with the master key. An
app that shares the vault can replace that one fact before the write. A write of `true` that
leaves the entry without the fact that proves it does not settle what the app owes the record:
the app keeps its custody note, and its next check proves the fact again. (An app that gets 403
can have no fact, and its note is settled without one.) A
fact that says a device keeps none is signed with
`sig` alone, when the app removes the key. A refresh that only forgets a replaced key signs
nothing. Other writers copy facts unchanged. So a device can lie only about itself.
`masterSig` shows that the device had the key when it made the fact, not that it still has it: a
reader that has not seen the later fact of a removal still accepts an earlier proven one that a
writer puts back (the counter `n` below).

`n` orders the facts of one device, so that a writer cannot put an older one back unseen. The
caller names it in `identity.signHolderFact`: one above the highest of the `n` of the verified
fact in the device's entry of the record it last read, the writer's own mark for that device and
the `n` of the proven fact its vault keeps. The executor signs it in. A reader that saw a fact refuses a record with an older one of
the same device. A reader with no mark for a device has only the fact it reads. Two facts with the
same `n` are not ordered. A writer can also drop a fact: the entry then counts as no copy and
raises no mark. `n` is at most 2^53 − 1 (section 2): a fact with a larger one has no signing
bytes, so it does not count and raises no mark. A writer whose next `n` would pass that bound
asks for no signature and writes nothing.

A pending revocation's `reason` is `left-host` or `account-deleted`. A device
entry's `operator` is absent, `null` or a bare `did:scid`, never a DID URL: a writer seals no
record with another value, and a reader refuses to open one.

**The request box.** A device key without the bot or the sign-in mark posts `{body, expires}` with `body`
`{kind: "send-master"}` or `{kind: "confirm-revoke", keyIds, rotate}`; `expires` lies at most 7
days ahead. A poster sends the post as `JCS({body, expires})`, the bytes its signed store
request's `bodyHash` covers; a host refuses any other bytes (`400 canonical`), even when they
hash to the `bodyHash`, so the hash a reader computes is the poster's. The host keeps the post
with the signed store request it came with, so a reader checks the poster itself
(`verify_posted` in the core): the request names the identity, `POST /v1/requests/<scid>`,
the poster's key id as `keyId` and the hash of `JCS({body, expires})` as `bodyHash`; its
`kelSeq` and `kelHash` name a position of the reader's log (a reader whose log has not
reached `kelSeq` reads the log first); the poster is a device key without the bot or the sign-in mark valid
at `kelSeq` and at the reader's head, so a request of a key revoked since does not count, as
the host drops it with the revocation; and its `coasys:store-request` signature verifies. The
store request's own `expires` and `store` are not read. A host keeps at most 16 open requests
per identity and 4 per posting key, so one device key cannot fill the box and keep the
identity's other device keys out. A request changes no key and no log event by itself.

**Write limits.** Offer opens (section 12), inbox writes, record writes and request posts of one
identity share a token bucket: 10 writes at once, then one per 60 seconds. Inside it each writing
key has its own bucket of 6, refilled one per 120 seconds, so one key cannot drain the identity's
bucket and keep the master and the other devices from writing. A write takes a token from both;
with either empty a host answers `429 {"scope": "identity"}` with `Retry-After`. A refused write
takes none. A host may set other numbers: a key's share is 6/10 of the burst (at least 1) at half
the refill rate.

**An executor as a device.** An AD4M executor is a device whose key is its wallet key. It
reads its joined inbox when it starts, when its wallet unlocks, when its key joins an
identity, and every 15 minutes, one read at a time. It reads a pre-join inbox only while a
device string it showed is valid (until `exp`, five minutes), at most once a second; showing
a new string, `identity.endPrepared`, `identity.acceptJoin` or a claim that needs no accept
ends the read. A claim held for accept (below) does not end it.

- A master key is the only body a joined inbox carries. An executor started without the
  custody channel (a server, a host) keeps no master key: it deletes each message of its
  joined inbox unopened and logs an error. Its claims never say `canKeepMaster`.
- On an executor with the custody channel (the desktop app's) whose claim carried the custody
  service's `enc` (`prepareDevice {enc}`, or `claimOffer` with `enc`), the device key's `enc` in the
  log is an X25519 key the custody service made for that link (a new one for every link: K9
  refuses an `enc` the log has held), so the executor cannot open a joined message
  and never tries. It leaves each message at the host and tells the operator on its machine of
  a new one once (`inbox-message {id}`, never a body). Its custody service then calls
  `identity.inboxSealed`, which answers each joined message as the host holds it, oldest first:
  `{id, sealed, scid, keyId, storedAt, expires}`. The custody service opens each with its own
  key, checks it against its copy of the log as above, stores a current master key and drops
  a stale one. A message stays until the custody service acknowledges it
  (`identity.inboxAck`, which on such an executor only the custody credential may call). Only
  the custody credential (which only the
  custody service holds) on a loopback listener of an executor started with
  `--custody-channel` gets this answer. The custody service hands the executor that
  credential as the first line of its stdin at start, and the executor keeps it in memory
  only: never in its environment or on its command line, which other processes of the user
  can read (`/proc/<pid>/environ`), as can the admin credential, which reads host files. An
  executor with `AD4M_CUSTODY_CREDENTIAL` or `AD4M_CUSTODY_CREDENTIAL_FILE` set refuses to
  start, and so does one given a custody credential shorter than 32 bytes. A network listener
  answers the custody credential as any wrong token. The admin credential, an app,
  a device-key login and an operator without a credential are refused (403
  `no-custody-channel`). The executor never opens a master key sealed to the custody service's
  key, so a master key a holder sends after the join is never in the executor's memory. A
  desktop linked before its log listed the custody service's key cannot open what was sealed
  to its old key: it is revoked and linked again.
- A master key in a pre-join inbox is dropped: a master key never travels before the device
  joined. A valid offer ticket is claimed under the executor's first-link rule (a record
  naming another identity refuses it; so does no record, except on a desktop's first run: an
  executor with the custody channel, no record and no identity may claim any offer, and records
  an identity as operator, `FirstRun`, only when its main agent joins it: the holder confirmed
  the match code, the add listing the device key is in the log and the operator on this
  machine accepted the claim; until then it may claim again, for the same or another
  identity), with `canKeepMaster` and the custody service's key as the claim's `enc` exactly
  when the custody service showed the device string with that key (`identity.prepareDevice
  {enc}`, the custody credential only); otherwise with the wallet's key and without
  `canKeepMaster`. Only a
  claim made shows the device string, the identity and the match code (`link-ticket`). The
  ticket is deleted either way; one whose log cannot be read now, or whose claim failed with a
  rate limit or an unavailable store, waits for the next read.
- Anyone who sees the device string can deliver a ticket, so a first-run claim is held:
  `link-ticket` and `identity.claimOffer` answer `needsAccept: true`, and
  `identity.joinStatus` answers `awaiting-accept` (the main agent is not bound, no record is
  written) while the claim is claimed or spent and not accepted. The person at the computer
  compares the identity and the match code and calls `identity.acceptJoin {offerId}` →
  `{accepted: true}`, before or after the holder confirms; the next `joinStatus` that reads
  `spent` binds the main agent and records `FirstRun`. A claim that sets no operator record
  (the record already names the identity) has `needsAccept: false` and binds on `spent`
  without accept. So that a ticket from someone else who saw the device string does not stop
  the person's own, the read goes on after a held claim, with at most 3 of its claims held at
  once: each is announced with its own match code, and further tickets wait at the host until
  a held claim is cancelled or its offer ends unspent. `acceptJoin` ends the read and cancels
  every other held claim the executor's reads made. One claim is accepted at a time:
  `acceptJoin` answers 409 `another-accepted`, naming the offer, while an accepted claim's
  offer is not `expired`, `cancelled`, `superseded`, `contested` or gone at the store (also
  when the store cannot answer), until `cancelJoin` cancels that claim. An accepted claim
  whose offer the store reports ended is cancelled at that check, so it never binds, even if
  the store later serves its offer as `spent`. A held claim whose
  identity the main agent joined already cannot be cancelled: when that identity is not the
  accepted claim's, `acceptJoin` answers 409 `already-joined`. `identity.cancelJoin {offerId}` → `{cancelled: true}` cancels any claim:
  it never binds, even if the holder confirms later, `joinStatus` answers `cancelled`, and a
  later accept is refused (409 `cancelled`). Both calls are the operator's on this machine
  (Operator, local only: an app, a network listener and a device-key login get 403), the
  custody credential included; both repeat as no-ops. 404 when the executor holds no claim
  on the offer (for `acceptJoin`: none awaiting accept); `cancelJoin` after the claim bound
  answers 409 `already-joined`. The executor does not tell the store of a cancel: the
  holder's add may still land in the log, listing a device key that never speaks for the
  identity until the holder revokes it.
- The decision on a claim holds on every path. A repeated `identity.claimOffer` (or ticket)
  for the same offer keeps the claim as it is: it answers `needsAccept` as the claim stands,
  a cancelled claim is refused (409 `cancelled`) and the offer named for another identity
  is refused (409 `offer-conflict`), both before the store is asked. `identity.publish` of
  the holder's add (or its replay after a 409) binds the main agent only as `joinStatus`
  would: the add names the offer it spent, and while this executor's claim on that offer is
  held or cancelled the head is answered but nothing is bound; an accepted first-run claim
  binds and records `FirstRun` in one write. A key the main agent's own incept lists, and
  the refresh of an identity it already speaks for, bind as before.
- The executor never opens the private record. It passes the record and request-box calls
  with a store request the caller signed with the master key, or signs one with its own key
  (always for a post). These calls speak for the device, so for the main agent only the
  operator and the custody service may make them, never an app; a managed user makes them
  for their own agent. The desktop's custody service opens the record key of its device's
  entry of `wrapped` with its own X25519 key when the log lists that key for the device. Where
  the log lists the executor's own `enc` key (a device that may not keep the master key), the
  operator there may have the executor open the record key of its own entry of `wrapped`
  (`identity.unwrapRecordKey`, local only). The app decrypts the record with that key after
  it verified the envelope's signature and the recovery key's attestation against the log.
  That app's writes are its device's: it seals
  the envelope naming the device key as `signer` with an empty `sig`, and the executor signs
  it with the device key before the put (it refuses an unsigned envelope naming any other
  key). A device write copies the recovery key and its attestation that still count, unchanged,
  and while the stored attestation is stale after a rotation it is refused rather than seal
  the record without it.

**The holder's side.** The 12 words are the root authority of the identity: they derive
every master key, the salts that open each rotation's commitment, and the recovery secret
that opens the private record, so their holder rotates, revokes and enrols a device without
any device of the log — and a rotation revokes no one's copy of them. An app that holds the
current master key:

- *Uses the master key only on a log that is not behind.* The log it reads comes from an
  executor that may be a host's, which can serve an older, valid prefix in which a key revoked
  since still stands, and, holding a device key, can add an event of its own after that prefix
  (that key's `unlink` of itself) so that it is as long as the log with the revoke. The app
  keeps, per identity, a mark: the seq and event hash of the highest log head it was served or
  published for a use of the master key. It does not use the key on a log whose head is below
  the mark's seq, or whose event at that seq has another hash. Before it publishes an event the
  master key signed, it keeps that event, which counts the same way until a served log holds it
  at its seq: an answer that is lost does not lower the mark. The keep is a compare-and-set:
  when another flow of the app already kept or marked another event at that seq or past it (the
  kept event chosen for replacement excepted), the keep is refused and nothing is published.
  Raising the mark is a compare-and-set too: when the mark already holds another hash at that
  seq, or when a higher head's log does not hold the mark, it does not change, and the app
  does not use the key (this stops a `revoke` or `unlink` as well).
  Apps or devices with separate stores are not covered: there the store takes one event per
  seq. A served log that ends under the
  kept event's seq gets it published again first, unless a publish of it was answered with a
  refusal of the event itself (400). The app records that with the kept event and does not send
  it again: the store takes later some of what it refused once (a `since` ahead of its clock),
  and the refused event would then take the seq of the one the person signs instead. It stays
  kept, since the refusal comes from the executor and does not prove the event never landed.
  When the app cannot read that record, it does not send the kept event either; the event
  stays kept.
  The kept event cannot land when it was refused so, when the executor refuses that publish for
  good, or when the served log holds another event at its seq (a
  device's `unlink` of itself, or another holder of the master key, was first; the event hash
  leaves out the proof, so a device's `unlink` of itself is the same event as a kept `unlink`
  of its key, which then counts as shown). Then a kept event with nothing left to do is
  forgotten: an `add` (it ends no key), a `revoke` whose every key the served log already
  revokes (the log takes one `revoke` per key, so the kept one could never land, and its
  `since` goes with it), and an `unlink` whose key is no longer valid at the served head. A
  key's `unlink` of itself does not make a kept `revoke` of it done: a `revoke` also ends what
  the key signed after `since`. Any other kept `revoke` or `unlink` may be replaced only by one
  the master key signs on the served head that ends every key it has left to end, at least as far
  (a key the log already revokes is not named again; an `unlink` does not replace a `revoke`, and
  a `revoke` without `since` does not replace one with a `since`); until then the key stays unused on that log. The mark
  has no such exit. A `rotate` is kept and marked in the same way, although the words sign it.
  A kept `rotate` is forgotten only when the served log already rotated to its master. When
  the served log holds another event at its seq, that log may be a fork of the one the
  `rotate` landed in (its answer lost, then a host's own event over the older log). A plain
  `revoke` or `unlink` goes past it, so a stolen device can still be ended: it is published on
  the served log, and the app keeps the `rotate`, keeps no event of its own over it and does
  not move the mark. Every other use of the master key is refused until another `rotate` from
  the words replaces the kept one.
  A kept `rotate` is published again only while the app still holds or stages that master. While its seq is
  free and it does not land, only another `rotate` may replace it. A `revoke` signed with a
  master key from the words is kept and marked too, so a later use of the app's kept key
  refuses a log without it. The app forgets a kept event only after the served log passed these
  checks and the mark was raised to its head, and it forgets only that event, named by its seq
  and hash: a publish answer that arrives late leaves a newer kept event. No signature by the
  app's kept master key follows a wait without these checks made again. A write of the private
  record that the master key signs makes them before the envelope is signed and before each
  store request is. A broken app
  store never stops the app from ending a key: a `revoke` or
  `unlink` is signed and published also when the app cannot keep the event, raise the mark or
  read either, since whatever head it is built on it only ends keys. Everything that hands out
  trust (an offer and its ticket, list requests, an `add`, the master key to a device) is
  refused then. An app that has not taken or used the key has no such mark, and a
  revocation made elsewhere is unknown to it until it is served. A revocation that races a push
  cannot be closed beyond the `since` rule (K17).
- *Links with the holder scanning.* It reads a device string, refuses one past its `exp` or
  naming another host, opens an offer bound to the string's `sign`, and puts the offer ticket,
  signed by the master key and sealed to the string's `enc`, at the string's pre-join address
  with `bind {scid, offerId, sign, r}`. Then it waits for the claim and confirms with the match
  code as for any link.
- *Gives the master key to a device that keeps it*, only to a device key valid at the head
  that the log lets keep it: a standing key of the `incept`, or a standing key whose `add`
  carries a co-signature over a claim that said `canKeepMaster: true` (the co-signature covers
  the flag, so the log proves it; at a link, only on a `device` offer). A key the log does not
  list, or a revoked one, gets nothing. The offer's kind counts only at the link: an `add`
  that spent a `node` offer, whose claim said `canKeepMaster` (an executor with the custody
  channel claimed it), lets the key keep the master key, so a later yes of the person (sending
  it, or answering its `send-master` request) gives the master key to that node device. That
  is by design: the device's co-signature said its custody service may keep it, and each send
  is the holder's own decision. The record's device kind decides nothing here: any
  linked device can write the record, so its kind is shown to people and grants nothing. After
  the `add`, the master key seals itself into a `master` body, signed by itself, to the `enc` key the log
  lists for the device key, and writes it to the device's joined inbox. Before the write the
  app keeps the push on a retry list of its own; it forgets it once the host takes it, or when
  the host refuses it for good, or when the device key has left the log. Every failure before
  the write (the log, the app's own store, a master key that is not the log's current one, an
  expired unlock) keeps it on the list. The app retries what is left at each start and unlock.
  A key goes only to a device the record lists: before each send the app makes sure of that,
  and sends nothing when it cannot. The holder marks the device `holdsMaster: "offered"`; the
  device proves its `holderFact` while it has the key in hand, and marks itself `true` with the
  key's `masterIndex` once its vault keeps the key. Only the operation that keeps the key does
  so, fenced by the vault's custody epoch: the app reads the epoch, then the index kept, then
  the record, then the epoch again before it writes. Moved, that write is not made: the app
  starts again from the new epoch, the note and what the vault keeps then, also with the same
  key still kept, and writes no `true` while a removal of the vault is pending. A check of
  custody that repairs a mark from its note stops instead, and a later check decides again.
  A take counts as a use for the mark above, also when the app never uses the key: it keeps the
  key only on a log that passes that check, and raises the mark to the log's head before it
  stores the key. A later refresh then refuses a log that does not hold that head. A log that
  does not list the key as its current master raises no mark; the app checks that on the very
  log it would mark.
  A take acknowledges the message only after the record says the device holds the key, so a
  failed write is made on a later take. The vault's custody note keeps the mark owed: a later
  refresh takes the waiting message again or, when none waits, makes the mark from the note. A
  take whose mark is refused while the recovery pair waits on the new master is owed the mark
  still: the key is stored with its proven fact, the message stays in the inbox until the mark
  lands, and the caller completes it with that fact (`complete_taken`). An
  `"offered"` never replaces `true`: the holder writes it only on a version where the device's
  entry is not `true`, and checks again on every newer version it reads after a stale one, so
  a device that took the key before the holder's write landed stays `true`. At a first link
  the device's entry (`false`) is written before the push, so a device that takes the key at
  once finds its entry to mark; that write too never replaces an entry that says `true`. A push
  that fails after a rotation marks the device `false`, unless its entry says it holds that
  master or a later one.
- *Removes the master key from a device* only while the record lists another copy of the
  current master key in another vault, signed earlier by that device and the master key. This
  does not prove that the copy still exists. A device counts while the record keeps a
  qualifying positive holder fact of it (a rename keeps the old fact, a rotation ends it). A device whose vault lost
  the key writes a fact that it keeps none at its next refresh by the custody service (below); a device that can no
  longer sign counts until it is revoked. A rolled-back store can show a removed copy. The
  recovery words remain the way back. A listed copy is another device valid at the head that
  the log lets keep it, listed
  `holdsMaster: true` with `masterIndex` equal to the index of the log's current master and a
  `vault` that is not this device's vault, and its own `holderFact` saying the same, that `vault`
  included. An entry
  offered, without an index, with a replaced index, without a vault id or without such a fact,
  an entry of another device key on this vault, and the 12 words, are no copy. The app checks
  this on the record version its write (this device `holdsMaster: false`, with its
  `holderFact` saying it keeps none) builds on, again on each
  re-read after a stale version. After the write, the app acknowledges each master-key message
  that waits in this device's inbox, so that a message whose take did not finish cannot bring
  the removed key back. The vault forgets the key only after the write and these
  acknowledgements; when the write or one of them fails, the app keeps the key and reports the
  error, and the person removes it again. The write may have landed with its answer lost, so the
  app tries at once to mark the entries it set to `false` from the vault again; its own entry,
  when its proof is older than the removal's fact, at its next refresh, with a new proof. That
  attempt is best effort: only a device whose own holder fact says it keeps a key in this vault
  gets a receipt that survives its failure, so another entry can stay `false`. When the vault cannot tell which key it keeps, if any, the app
  forgets none and reports an error, but still discards a staged key that is not ahead of the
  log and empties the retry list of the identity; so a second removal on an emptied vault is
  an error too, and it finishes a removal whose forget landed and whose later step failed. A master key sent after the removal is a new delivery. Of two
  devices removing it at once, the second write builds on the first's version and is refused.
  Against a holder mark of an app that shares its vault, the removal first reserves: it moves
  the custody epoch before it reads the record, and forgets the key only at the epoch that its
  release (below) reads after that. A mark
  that read the epoch before and reads it again after writes nothing. A mark that passed that
  second read before the reservation read the record before the removal's write, so the host
  takes only one of the two on that version: a mark that lands first is written over, and a
  mark that comes second is stale, reads again and finds the epoch moved. A mark that begins
  after the reservation may land before the removal's write, which goes over it; between that
  write and the forget its proven fact is older than the removal's, so it writes nothing (an
  app without the custody channel signs no fact in its removal, and there such a mark can say
  "held" until the forget, after which the removal marks again). A proof for a key stored
  before the reservation is not kept after it. A key stored after the release read the epoch is
  not forgotten, and the person removes it again (the two answers are below). A key stored between the reservation and that read belongs to the epoch the
  forget takes.
  The removal also pushes a release on this device's custody note (the vault's own note, under
  the reserved key `vault`, takes the same release) before its record write. While the vault's
  release holds the current custody epoch, a mark through any device key on the vault writes no
  `true`. A store, a promote or a forget moves the epoch past it. The removal takes the vault's
  release out after the forget, and both releases on every failure. After a forget that removed
  the key, the release on this device's note stays: that device's mark says `false` until it
  gets the key again.
  A take or another acquisition by this same device can supersede the release: its layer on the
  note lies over it before the removal's record write. The removal then writes nothing, does not
  ask the vault to forget, and reports `CustodyNoteMoved`; the mark is that acquisition's. When
  instead the forget itself keeps a key installed after the release (`Forgot::Kept`), the app
  marks this device from the vault and its note, marks again the entries of other device keys on
  the vault that its write marked `false`, and, when those writes succeed, reports
  `CustodyMoved`. After a failed step the removing device writes its
  own receipt and mark again only when its write found its entry holding on this vault and its
  own `holderFact` said that it keeps a key there (of the index the vault keeps or an earlier
  one). When the vault keeps no key, the app writes `false`
  on the entries that still name this vault.
  Those other devices asked for no removal, so before its record write the removal puts a
  receipt on the custody note of each whose own `holderFact` says that it keeps a key in this
  vault (of the index the vault keeps or an earlier one), for the index the vault keeps: below
  that note's open intents and never over a release. The entry's `holdsMaster` and `vault` alone
  earn no receipt, because any linked device can write them. It takes the receipt out once its
  own write marked the entry `true` again; it writes that mark over a `true` that is there
  already, which any linked device can write. When that write fails too, or the app stops before the forget, the
  receipt stays, and that device's next check of its custody writes the mark while the vault keeps the key. An app
  that stops after the forget can leave the receipt too, but the vault keeps no key, so that check writes no mark. The removal's record write can still
  be on its way when that device marks: a store after the removal read the epoch ends its release.
  The mark's new record version makes that write stale. A removal that forgot the key takes out these receipts, its
  own and those of earlier attempts. The receipt is for one index: after a rotation it writes
  nothing and the entry stays `false`. After a removal that was cut off, no mark says `true`
  until the custody epoch moves.
- *Says that its vault lost the key.* A vault can lose the key with no removal: it is wiped,
  or the app is installed again and the device key survives. When a refresh of a live identity
  finds that the vault keeps no key, none waits in the inbox, and the record still lists this
  device `holdsMaster: true`, the app writes `false` on that entry, with its `holderFact` saying
  it keeps none, and on the entries that name this vault. The entry of this device goes `false`
  whichever `vault` it names, because a wiped vault has a new id. An app that is not the custody
  service writes the `false` without a `holderFact`, so the older one stays. A later refresh of
  the custody service that finds that entry `false` beside a fact saying that the device keeps a
  key writes the fact that it keeps none. The app writes nothing while
  the vault cannot say whether it keeps a key, or while a removal of the vault is pending. These
  conditions are checked on the record version the write builds on. An intent or a receipt on
  the device's custody note stops nothing, and the write leaves the note as it is: such a layer
  can stay after its take stopped or its mark failed. So that such a `false` never lands over a key the device
  got again, a device removes a receipt only after a record write of its own, also when its entry
  says `true` already: the `false` then builds on an old version, is refused and is checked
  again, or lands first and the mark replaces it. A promote cut off before its receipt writes no
  mark. The next refresh then marks from the device's intent when the `false` landed first, or
  carries a listed entry forward, whose newer version stops a `false` still on its way. The
  intent stays until that write lands with its proof, so a `false` that lands first is repaired
  from it. A
  `false` written without a `holderFact` is the exception: the entry stays `false`. A read that must not acquire a key or ask the
  person for anything, such as a list of devices, does not run a refresh, which takes a master
  key that arrives in the inbox. It runs the loss-only operation (`unlist_lost_master`), which
  makes this write and nothing else. It reads no inbox, so it writes also while a key waits there,
  and that key stays for a later take. It writes nothing while the vault has a staged key, which
  is for a refresh to promote or discard.
- *Lists itself at creation.* The record's first version, written right after the `incept`
  lands, lists the creating device as `d1` with `holdsMaster: true`, `masterIndex` 0, the
  `vault` id of the vault that keeps master #0 and its `holderFact`, so it
  counts as a copy and a rotation on another device sends it the new master key. When custody
  moves before the vault keeps the proof of that `holderFact`, and the vault still keeps master
  #0 with no proven fact, the first version lists `d1` with `holdsMaster: false` and no new
  fact. Before it
  stores master #0, the app writes an intent on its custody note, with the words' recovery key
  and master #0's attestation. The store makes the intent a receipt before the app publishes the
  `incept`. A vault that cannot save the note publishes nothing. When the first
  write, or a step before it, fails, or the app finished the publish later without the words,
  its next refresh writes the first version from that note, so this first version names the
  recovery key too, signed by master #0, and the words open it. A refresh adds the key the same
  way to a record that another write made meanwhile without it, and never over a recovery key
  that the record names. When another device made that record, it does not list the creating
  device: the same write adds its entry and leaves the other entries. A mark that leaves the record without a recovery key keeps the note. The
  repair runs only while that note is saved and the record is missing, or lacks the key or the
  mark. A creation write that landed with its answer lost leaves the full record: the next
  refresh finds it, writes the mark again and clears the note.
- *Chooses who gets a rotated master by its own word, on a log read last.* After a rotation the
  app writes the record, then reads the log and the record again and sends master *n*+1 only
  to the devices
  that stand at that head, that the log lets keep it, that the record lists with `holdsMaster`
  `true` or `"offered"` and whose own `holderFact` counts (above): a mark another device wrote,
  and a device whose fact says it keeps none, get nothing. A device that was offered the key and
  never kept one has no such fact, so it asks with `send-master`. A key ended, or a device
  that removed its master key, during the write gets nothing. Each push checks the mark again before
  it seals. When the app's vault cannot say which key it keeps after the rotation, the record is
  not written and nothing is sent; the rotation stands and reports it.
- *Keeps a rotated master key before the rotation is public.* A rotation (from the 12 words,
  in a restore too) stages master *n*+1 in the vault before it publishes the `rotate`: staged,
  the key is durable but signs nothing, and the vault's kept key is still master *n*. A vault
  that refuses to stage stops the rotation before anything is published, and a vault refuses to
  replace a staged key with one of an earlier master. A publish the host
  refuses for good discards the key that rotation staged, and revokes nothing; the vault keeps
  an opaque owner token beside each staged key, so a rotation discards only the key it staged
  itself, never one another app on the device staged after it; after a publish whose answer
  never came the key stays staged, since that publish may still land. Once the `rotate`
  landed, the vault promotes the staged key to its kept key; a failed promotion is reported
  with the rotation, which stands. When the staged key is gone and custody moved during the
  publish, the app stores that key again only if the vault still keeps it or a later one: else
  it may have been removed, and the failure is reported. Every app on the device shares the vault, so a refresh in
  any of them may find a staged key, and judges it by its master index against the log's
  current master index: **equal**, it promotes it (and lists the device holding it, with a
  fact the key proves; where the vault refuses the proof and keeps the key with no proven fact,
  it lists the device `holdsMaster: false` and signs no fact), after the log passed the check of the mark and kept event above;
  **ahead**, it leaves it staged (a rotation's publish may be on its way); **behind**, or the
  identity has ended, it discards it (a later rotation superseded it, or its publish was
  refused long ago). A rotation whose own promotion finds the key already promoted by such a
  refresh keeps it all the same. Promotion goes by master index only: the words derive the
  key at each index, and the staged key is not checked against the commitment in the log.
- *Signs no rotation on a short log.* A rotation from the words (a restore on a new device
  has no memory of the log) first asks the key index for the master it is about to name,
  *n*+1. When the index already lists it for the identity, the log served ends before a
  rotation already made: the app signs nothing, since its event would be a second one by
  master *n* at a taken position, a fork. This catches a stale log, not a host that
  withholds the rotation from its key index too.
- *Locks out every device in a restore unless the person unticks it.* The person sees each
  device key valid at the head with what the log says of it (its key id, the seq that added it,
  whether it may keep the master key) beside the record's name and kind, and every one starts
  ticked: a stolen device that can write the record could otherwise call itself a server. It
  reports apart the picked keys that another `revoke` had already ended with another `since`
  than the person's.
- *Restores only where it can enrol.* A restore on an executor that speaks for another
  identity, or whose own key the log ended, is refused before anything is published, and the
  key is checked again on the log each build of the rotation stands on. The
  enrolment's link is signed with the new
  master derived from the words, without an unlock of the vault.
- *Finishes a restore without the words again.* A restore whose rotation landed but whose
  enrolment (the vault's promotion, the link of this device) failed reports the rotation as
  standing with the failure; the restore finishes from the master key it already holds, without a second
  rotation. When the executor accepted the link's claim and the listing event did not get
  through, a repeat confirms the same offer while it runs, since the executor accepts no other
  claim. When the log already lists the device key and its executor records no identity, the
  app publishes the listing event again, which the host already holds, so the executor records it.
- *Refreshes a rotated-out master key* by taking the current one from its joined inbox, else
  asking a holder with `send-master` and then forgetting its own key, so a request that fails
  to post is made again at the next refresh. It forgets its key only when
  the vault can tell the key's index (authenticated with the key, not a note beside it) and
  that index is behind the log's current master; a key whose index it cannot tell is kept. Once
  the identity ended no master key is current: it forgets the kept key and asks for none.
- *Delivers at least once.* Delivery of a master key is at least once: a push whose answer
  was lost stays on the retry list and is put again, so a device may find the same master
  key in two messages, or take an older one after a newer one is already kept; a request
  answered whose delete failed stays in the box and may be answered again. Both sides act
  idempotently: a device keeps a master key it already keeps without change and never lets
  an older one replace a newer kept one (its vault forgets or replaces a key only on the
  index it checked, a shared custody folder is generation-aware), writes no record that says
  so already, acknowledges each message once its record says it holds the key, and the holder refuses a `confirm-revoke` naming a key no longer valid at the
  head before it signs anything.
- *Writes the record* by reading the newest version, applying its own changes (a device's
  entry, a name, `holdsMaster`, a pending revocation), dropping the entries of keys no
  longer valid at the head and the pending revocations of keys that are revoked (an `unlink`
  leaves a pending revocation), sealing the result as the next version to every reader of the
  log, and writing it. When the host answers a stale version, or that the readers changed, it
  reads and merges again. The holder writes after each link and each revocation.
- *Answers the request box* only on the person's yes, after checking that the device named
  posted the request (its signed store request, by that device key at a position the log
  holds, covers `JCS({body, expires})`) and that it still holds (not past `expires`; a
  `confirm-revoke` names keys valid at the head): `send-master` as above, `confirm-revoke` with a
  `revoke` signed by the master key that carries the `since` the person names, if any (one with `rotate` needs the 12 words: a `rotate` that unlinks the keys to revoke that are still valid comes first, so the log itself shows them ended at the rotation (a key already unlinked ended earlier), then the `revoke` of all of them signed by master *n*+1 (a revoke wins over an unlink), so a log a rival event froze, which accepts only a `rotate`, recovers; the keys being revoked are not sent master *n*+1. A rotation that landed with the `revoke` failed, or with the log moved to another master before it, is reported as such (the master is rotated, the keys are not revoked), and a separate resume publishes only the revoke, for the identity the pending revoke names, signed by the master that rotation made current, with a `since` the caller may correct; once the log moved to another master the resume is refused and a new revoke-with-rotation starts over. A restore's device is enrolled only after its lock-out is revoked). It then deletes the
  request with a store request the master key signs (after a rotation, master *n*+1). A deletion
  that fails (an unlock that expired by then signs none) does not undo the answer: the app
  reports both, and the request stays in the box. After a rotation that landed with the `revoke`
  failed, the request stays until the resume, except when the rotation unlinked the device that
  posted it: the host has then dropped it, and the resume counts a deletion that answers `404`
  as done.
