# Log admission

The identity store admits a new key log in one of two ways: with a **vouching note** that the platform's vouching service redeemed, or through the **brake**: a proof of work plus token buckets per sender address and for the whole store. A log that the store holds already appends more events without either.

**Why:** A new log costs the store storage for good, so the store asks for either a vouch (a person the platform knows) or work and a share of a limited rate. The proof binds to the SCID and a one-use challenge, so one solved proof opens one log.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

1. `POST /v1/logs/{scid}/events` carries the events and, for a #0, either `vouch` (a token for the vouching service) or `pow`, never both. A request with a log's later events needs neither.
2. With `pow`, the brake takes a token from the sender's bucket (the address, IPv6 by /64; behind `TRUSTED_PROXIES` the address comes from `CLIENT_IP_HEADER`) and from the store-wide bucket, before any signature check. A refusal answers `429` with the scope. Failed proofs and bad requests draw on a failure bucket.
3. The proof is solved over the SCID and the nonce of a challenge from `GET /v1/pow`. The challenge carries its bits and its `expires` under a tag, so it is checked at the cost it was issued at, and the store spends it once.
4. With `vouch`, the store redeems the token at `VOUCH_URL` and keeps a signed **note** beside the log (`vouched`, `note` in a log page). A note can also be attached later (`identity.attachNote`, `POST /v1/notes/{scid}`) by a device key without the bot mark or by the current master key. A client reads a note as vouched only under a key of `VOUCH_KEYS`.
5. `GET /v1/metrics` shows the bucket levels and no address.
6. On an executor, `identity.powParams` reads the cost and a challenge, and `identity.publish` passes the `pow` to the store unchanged. A refusal comes back as data (`error.data`), never as text to parse. The desktop identity window solves the proof in `create` and reaches a note through its email check ([ad4m-custody](../../../../ad4m-custody/AGENTS.md)).

</details>

<details><summary>Where in the code</summary>

- [identity-store/src/brake.rs](../../../../identity-store/src/brake.rs): the sender, the buckets, the challenge and `check_pow`. [log.rs](../../../../identity-store/src/log.rs): `Store::append` and its `Admission`. [vouch.rs](../../../../identity-store/src/vouch.rs): the vouching service client and the notes.
- [ad4m-identity-core/src/pow.rs](../../../../ad4m-identity-core/src/pow.rs), [vouch.rs](../../../../ad4m-identity-core/src/vouch.rs): the proof and the note format.
- [ad4m-identity-client/src/pow.rs](../../../../ad4m-identity-client/src/pow.rs): `solve_for`. [rust-executor/src/identity/service.rs](../../../../rust-executor/src/identity/service.rs): `pow_params`, `attach_note`.

</details>
