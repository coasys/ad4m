# Admission

The identity store admits a new log (event #0) in one of two ways. With a **proof of work**, it checks the nonce against the SCID: a new identity asks for no email check and no captcha, and the client solves the proof. With a **vouch token**, it redeems the token at the identity services and keeps the signed **vouch note** beside the log. A store with `VOUCH_REQUIRED` admits only by token.

**Why:** The proof of work is the brake on new logs and needs no service, so a store without identity services can still admit a log. A store that wants one identity per email address requires a token: the store never sees the address, the identity services check it and sign a note. The store keeps the note, so any reader can check it under the service key.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

The **identity services** are an external Worker. Its page `/email?did=…&state=…&return=…` takes the address, a captcha and the mailed code, and sends a one-use token for that DID (valid 30 minutes) to `return`, a loopback address of the custody service. `GET /api/vouch/key` answers the key that signs notes. One address vouches one identity.

1. A create sends event #0 with no token, and the executor solves the proof (`GET /v1/pow` for the bits, on a blocking thread) and puts it in `AppendRequest.pow`; a store that asks for more than `pow::MAX_SOLVE_BITS` gets no proof: the append goes without one and the store chooses (a store with `VOUCH_REQUIRED` answers `vouch-required`, a proof-only store refuses with `pow-required`, which the person is told in plain words; the client never solves above the cap). Only a store that answers `vouch-required` sends the person to the email check: the custody service opens the services' email page in the system browser for the DID and takes the token on its loopback ([Master key](master-key/README.md)), and a token the store refuses starts the check again for the same DID. For an identity kept unpublished, a later create that meets `vouch-required` runs one check, which offers to discard it; if the store refuses that token too, the step ends unfinished and the next create resumes it (the same confirmation as for one the store refused for good). `CreateFlow::vouched_by` keeps the token. `finish` sends it with event #0 as `identity.publish`'s `vouchToken`; the executor puts it in `AppendRequest.vouch` and sends no proof. The identity site solves the same proof in the browser (`powSolveRange` of `@coasys/identity-wasm`).
2. `Store::append` runs every check of the append first (`Admission::VouchCheck`, nothing committed). A refused append spends no token.
3. `Store::redeem` posts `{token, did}` to `{IDENTITY_SERVICES}/api/vouch/redeem` with `Authorization: Bearer {VOUCH_CREDENTIAL}`. The note must verify (`note_vouches`) under `VOUCH_KEYS`, or else under the key fetched from `/api/vouch/key`. If a fetched key fails, the store fetches it once more before it refuses the note.
4. `append_admitted` commits the log and the note together (`Admission::Vouched`, `admitted_by = 'vouch'`). The `notes` table holds at most one note per log.
5. A log page carries `note` and `vouched`: `vouched` is true when the note verifies under a key the store knows.

| Case | Answer |
|---|---|
| The service says `409` (address used) or `410` (token spent, expired, other DID) | `403 {error:"vouch"}` |
| No `IDENTITY_SERVICES`, service down, `5xx`, `401`, or a note that does not verify | `503 {error:"vouch-unavailable"}` |
| No token and `VOUCH_REQUIRED` | `403 vouch-required` |
| No token, no `VOUCH_REQUIRED`, a `pow` that fails `POW_BITS` | `403 pow` |
| No token, no `VOUCH_REQUIRED`, no `pow` | `403 pow-required` |
| No token, no `VOUCH_REQUIRED`, a `pow` that meets `POW_BITS` | admitted |
| Token and `pow` together | `400 vouch-and-pow` |
| Token or `pow` on an event that is not #0 | `400 malformed` |
| Event #0 that the store holds, sent again with a token or `pow` | `409` with the stored head; the token is not redeemed again |

- A log that has no note can get one later: `POST /v1/notes/{scid} {token}`, signed by a device key without the bot or sign-in mark, or by the current master key (`Store::attach_note`). A log with a note answers `409 already-vouched` before the redeem.
- A proof of work is a 16-byte `nonce` where `sha256("coasys:pow" ‖ scid ‖ nonce)` has `POW_BITS` leading zero bits. It binds to one SCID. `GET /v1/pow` tells the bits.
- Every admitted identity also gets **membrane passes**, with a note or without one (the proof of work is the brake): `POST /v1/pass`, signed by a device key (a bot key too; not a sign-in key, not the master key), answers `{pass: {did, key, exp}, sig}`, the store key's signature of the pass for that key (3300 s). It refuses a sign-in key (`sign-in-key`) and a DID in `DENY_DIDS` (`denied`, the one deny list) with `403`. The services of a universe (the bootstrap store gateway, the link server for a new room or an auto-admit join, the identity store for a `did:key` agent record) accept those writes only with a pass and a request signature by its key; the executor adds the header to every write to a service of its seed, and a service ignores it on a route that needs none ([Universes](../../executor/universes.md)), and the relay-login service (`relay-login/`) gives a TURN login only with them, for 12 hours (the pass is the proof at the door, not the length of the login); they check both offline against `identityStore.keys` (`Store::make_pass`, `ad4m_identity_core::membrane`; section 18 of the spec).
- `export` writes the note with the log. `import` keeps it only when it verifies under `VOUCH_KEYS`; it never fetches the service key. Without a match, the log is imported with `vouched` false.

</details>

<details><summary>Where in the code</summary>

- [vouch.rs](../../../../identity-store/src/vouch.rs): `Store::redeem`, `Store::attach_note`, `fetch_service_key`, `note_vouches`, `put_note`, `log_page_vouched`.
- [relay-login.js](../../../../relay-login/src/relay-login.js): the relay login a pass admits to.
- [log.rs](../../../../identity-store/src/log.rs): `Store::append`, `Admission`, `admit_new_log`.
- [transfer.rs](../../../../identity-store/src/transfer.rs): notes in export and import.
- [pass.rs](../../../../identity-store/src/pass.rs): `Store::make_pass`. [membrane.rs](../../../../ad4m-identity-core/src/membrane.rs): the pass, the request and `verify_header`.
- [lib.rs](../../../../identity-store/src/lib.rs) and [main.rs](../../../../identity-store/src/main.rs): `Settings` and the env vars `IDENTITY_SERVICES`, `VOUCH_CREDENTIAL`, `VOUCH_KEYS`, `VOUCH_REQUIRED`, `POW_BITS`, `DENY_DIDS`.
- [vouch.rs](../../../../ad4m-identity-core/src/vouch.rs), [pow.rs](../../../../ad4m-identity-core/src/pow.rs): the note signature and the proof of work.
- [email_page.rs](../../../../ad4m-custody/src/email_page.rs): the email page's URL and the loopback listener for its answer.
- [create.rs](../../../../ad4m-identity-client/src/flows/create.rs): `CreateFlow::vouched_by`.
- [types.rs](../../../../rust-executor/src/identity/types.rs): `PublishParams.vouch_token`.

</details>
