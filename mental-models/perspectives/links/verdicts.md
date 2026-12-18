# Link verdicts

A **link verdict** says whether a link counts: `valid`, `invalid` (with a reason), `cantCheck` or `flagged`. The executor derives it from the link's signature and from the key log that lists the signer, if one does.

**Why:** A signature shows which key signed a link. Only a key log shows whether that key is a person's device key at the point of the log that the link names. A verdict that the executor derives and can change lets it keep a link that it cannot judge yet and judge it again later.

**Parent:** [Links and store](README.md)

<details><summary>How it works</summary>

| Verdict | Logic reads (values, counts, votes, roles) | Display reads |
|---|---|---|
| `valid` | count it | show it |
| `invalid` | exclude it | hide it |
| `cantCheck` | exclude it until a re-check | show it with the verdict |
| `flagged` | exclude it | show it with the verdict |

On wasm32 the counting column shifts for value and display-model reads (item 7): every shown verdict counts, `invalid` never does. Authority reads (actions, role grants and tombstones) still take `valid` only.

[Querying](../querying/README.md) says which read does which.

1. **Anchor.** An agent whose identity log lists its key as a device key signs a link with `proof.anchor`: the trusted seq of that log (`create_signed_link`, `identity::anchor_for`). The signature covers `coasys:link` `{data, timestamp, anchor}`. A link without an anchor signs the same bytes as any other [expression](../../agents/identity/signing-and-verification.md).
2. **Check.** `identity::check_signed` checks the signature, then judges the signer against the key logs in memory (`verdict::judge`). The check fetches no key log. A write, a sync, a bulk import or a re-check reads the signers' logs first (`prepare_link_signers`; the import: `Resolver::read_import_signers`).
3. **Rules.** A signature that does not hold is `invalid`. When no log lists the key, a link without an anchor is `valid` and a link with one is `invalid`. A link signed by a master key of a log is `invalid`. When a log lists the key as a device key, the executor judges the link at the anchor, and a link without one at the seq that added the key. The link is `invalid` when the key is not added yet, revoked or unlinked at that seq. A link with an anchor is `cantCheck` while the trusted seq does not reach the anchor or the event that added the key, and while the executor does not know whether a log lists the key.
4. **Fresh head.** A link by a listed key that the executor does not count yet is `valid` only when the identity store confirmed the log's head in the last 60 s (`ADMIT_FRESHNESS`), else `cantCheck`. A link that a local agent signs in the call that writes it needs no fresh head. A link without an anchor is also `cantCheck` when the executor asked about its signer and has no answer yet. A bulk import judges by what it read about the signers before its load, however long the load takes.
5. **Later revocation.** A key revoked after the anchor leaves a link `valid` only if the executor counted the link before it learnt of the revocation, else `flagged`. A `revoke` can name a `since` time. A link of that key that the executor first received at or after `since` is `flagged` ([Oxigraph store](oxigraph-store.md) records that time).
6. **Person.** A `valid` link whose signer a log lists gets a `person`: the log's `did:scid` (for a bot key, its owner). Such a link of a [bot](../../agents/identity/person-identity/bots.md) key also gets `byBot`. `author` stays the signing key. The executor derives `person` and `byBot`; the signed link does not carry them.
7. **Web executor** (wasm32). The web executor holds no key logs. Every signer's log is `SignerLog::Unknown`. A bad signature is `invalid`. An anchored link is `cantCheck`: the log that lists the key cannot be read. A good unanchored `did:key` link is `valid` only when one of this executor's agents signed it in the write call (`check_signed_own`); on every other path (`check_signed`, `check_signed_entered`, `check_signed_import`) the stub turns `valid` into `cantCheck`, as a native import judges a signer whose log it does not hold. `person` and `byBot` are absent. `LinkVerdict::counts` counts every shown verdict there — `cantCheck` included, `invalid` never — so such a link hydrates models and passes `proofValid "true"` filters while its stored `verdict` keeps `cantCheck` for a UI's "unverified" marker. Authority reads do not follow that policy: `LinkVerdict::authorizes` (`valid` only, every target) decides SDNA actions (`first_target`, the SHACL action links), role grants and tombstones (`compute_proof_valid`) and `signatures::verify`. The link rows persist the verdict, signed with the judge's version (`VERIFIER_VERSION`): a rebuild writes it back and judges a proof again only when its row's verdict is missing or another version's — so a `cantCheck` stays (the signer's log still cannot be read). [Web executor stubs](../../agents/executor/web/stubs.md).
8. **Re-check** (`run_recheck`). When a key's verdict in a log changes, the executor judges that key's stored links again, after the write in progress has committed. Every 60 s it judges `cantCheck` links. A changed link goes out as an update: Prolog, notifications, live queries and flows see it, and owners get `link-updated`. A stored `valid` is never replaced by `cantCheck`.

</details>

<details><summary>Where in the code</summary>

- [identity/verdict.rs](../../../rust-executor/src/identity/verdict.rs): `LinkVerdict`, `InvalidReason`, `judge`, `replaces`, `VerdictChange`.
- [identity/resolver.rs](../../../rust-executor/src/identity/resolver.rs): `check_signed_with_provenance`, `CheckedLink`, `ADMIT_FRESHNESS`, `Resolver::prepare`, `ImportSigners`.
- [identity/mod.rs](../../../rust-executor/src/identity/mod.rs): `check_signed`, `prepare_link_signers`, `anchor_for`, `run_recheck`.
- [web/stubs/identity.rs](../../../rust-executor/src/web/stubs/identity.rs): the same checks on wasm32. `anchor_for` returns `None`. `service` returns 503.
- [agent/signatures.rs](../../../rust-executor/src/agent/signatures.rs): `signature_holds`, `anchored_signing_bytes`.
- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `recheck_links`, `get_links_shown`.
- [identity/AGENTS.md](../../../rust-executor/src/identity/AGENTS.md): the full rules, under "Links: anchor, verdict, person".

</details>
