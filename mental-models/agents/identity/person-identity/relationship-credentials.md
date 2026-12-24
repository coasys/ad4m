# Relationship credentials

A **VRC** (relationship credential) is a statement that two people signed together. Each signs with a device key of the person's identity, over the same terms: the two DIDs, a context, a time, a nonce, the key ids and the head of each key log. Anyone checks it against the two key logs. A person keeps their VRCs in the identity's private record, and in no perspective; the executor keeps none.

**Why:** A person can show a relationship without a third party that vouches for it. The check needs only the key logs, the same logs that every link check already reads. A key log has no clock, so each signature names the log head that its signer saw, and a revoke that carries a `since` time ends only the credentials made after that time.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

1. The first person calls `identity.vrcOffer`: the executor opens an offer for its device key (the DID, key id, `enc` key, a nonce and the log head) and keeps it for 5 minutes, for one proposal. The app shows the offer as a QR code.
2. The second person scans it and calls `identity.vrcPropose` with a context (1 to 128 bytes). The executor checks that the offered key is valid at the offered head and that the offered `enc` is the log's, signs its half of the terms (the lower DID is `a`) and seals the proposal to the offered `enc` key.
3. The sealed text goes to the first person by QR code or NFC, not through the identity store: a joined inbox takes writes of its own identity only ([Device inbox](store-data/device-inbox.md)). `identity.vrcReceive` opens it, matches the open offer, signs the other half, checks the whole credential and answers it with a sealed accept. A proposal opens once.
4. The second person calls `identity.vrcReceive` on the accept, matches its open proposal and gets the same credential.
5. A check (`identity.vrcCheck`, or `check_vrc` in a client library) reads both logs and refuses, with the end `a` or `b` named, when: the DIDs are not in order or the `id` is not the hash of the terms; a log is not at hand or does not hold the anchor head; the key is not listed at the anchor, or is unlinked or revoked there; the key is revoked later without a `since` time, or with one that is not after the time of the credential; a signature is bad; or the time is more than 5 minutes ahead. A revoke whose `since` is after the time of the credential does not end it.
6. The time is set by the signers. A thief of a revoked key can date a credential before the revoke's `since`, but needs an anchor from before the revoke.
7. The app checks the credential again and writes it, as both people signed it, to `credentials` in the identity's private record ([Private record](store-data/private-record.md)). The executor never opens that record, so it keeps no credential and has no call that lists them: the app reads the record. A second device of the identity reads the credential once the record syncs. The record is last-writer-wins by whole version; a write that meets a newer version reads it, merges (a credential with a known `id` stands as it is) and writes again. A newcomer may show the credentials it reads from the record as vouches: the app passes them to `neighbourhood.requestAdmission`, and the executor seals them in a signal to one member ([Neighbourhood admission](../../../perspectives/neighbourhoods/admission.md)). They never enter a neighbourhood's links.
8. A guardian of a [social recovery](master-key/social-recovery.md) must hold a credential with the owner, and its approval carries it. A person finds people to make a credential with by [discovery by trust](discovery-by-trust.md): the app passes its credentials to the discovery calls, and the offer a far end consented to comes back to `identity.vrcPropose`.
9. An executor in custody mode does not hold the `enc` key of its device key; its `identity.vrcOffer` answers `409 no-enc-key`.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/vrc.rs](../../../../ad4m-identity-core/src/vrc.rs): `Vrc`, `check_vrc`, `VrcError`.
- [ad4m-identity-core/src/lookup.rs](../../../../ad4m-identity-core/src/lookup.rs): `LogLookup`, `ChainLookup` (the one lookup that the guardian check of social recovery uses too).
- [ad4m-identity-core/src/inbox.rs](../../../../ad4m-identity-core/src/inbox.rs): `InboxBody::VrcProposal`, `VrcAccept`, `check_vrc_payload`.
- [rust-executor/src/identity/vrc.rs](../../../../rust-executor/src/identity/vrc.rs): the calls.
- [ad4m-identity-client/src/flows/vouch.rs](../../../../ad4m-identity-client/src/flows/vouch.rs): the app's flow, which checks the credential again and writes it to the record, and reads the credentials.
- [ad4m-identity-core/src/record.rs](../../../../ad4m-identity-core/src/record.rs): `PrivateRecord::credentials`.

</details>
