# Perspective overlays

A **perspective overlay** is an owner's private [Oxigraph store](links/oxigraph-store.md) attached to one base perspective. A caller reads one logical graph made of the base and that caller's overlay; another owner's overlay never enters it.

**Why:** Owners can hold candidate or private links beside neighbourhood data and still join them in one query, without making another perspective or sync membership.

**Parent:** [Perspectives](README.md)

<details><summary>How it works</summary>

```
base PerspectiveInstance
  ├─ base SparqlStore                         link:HASH
  ├─ Alice overlay — SparqlStore + DB record  link-overlay:HASH
  └─ Bob overlay   — SparqlStore + DB record  link-overlay:HASH

Alice's reads = base + Alice overlay
Bob's reads   = base + Bob overlay
```

1. `PerspectiveInstance::ensure_overlay` gets or creates the store under `perspectives/{uuid}/overlays/{sha256(owner-did)}/sparql_store`. A `perspective_overlay` row in SQLite records base UUID and owner DID. There is no overlay `PerspectiveHandle`, `PerspectiveInstance`, link language or background task.
2. A scoped read uses `UnionDataset`, one SPARQL dataset over the two stores. Index scans also cover both. When the same signed link is in both, the overlay copy wins by reifier digest. Distinct reifier prefixes keep their annotations apart.
3. `perspective.ensureOverlay` returns the caller's record. `perspective.overlayLinkMutations` signs and writes directly into that caller's store, never through a union view and never to a link language. Status remains link metadata.
4. Live queries, abstract-class triggers and notifications evaluate per owner. Overlay link events and update revisions reach only that owner; base changes reach every owner, each with their own overlay. A scoped status adds only that overlay's write counters to the base counters.
5. Base removal deletes every attached record and directory. Owner departure deletes that owner's overlay in the same serialized handle update. Main-agent re-key checkpoints its overlay to the new DID before changing owners, rejects a prepared write or new store under the retired DID, and carries pending subscription changes with it. Hosted snapshots include the overlay ownership registry beside the checkpoints and restore it before reopening; a missing checkpoint aborts reopening instead of exposing an empty overlay.

</details>

<details><summary>Where in the code</summary>

- [perspective_instance/overlays.rs](../../rust-executor/src/perspectives/perspective_instance/overlays.rs): registry, scoped views, writes, lifecycle, re-key and backup handles.
- [union_dataset.rs](../../rust-executor/src/perspectives/union_dataset.rs): `QueryableDataset` over base plus one overlay, with duplicate suppression.
- [sparql_store.rs](../../rust-executor/src/perspectives/sparql_store.rs): scoped reads, writes, index unions, generations and overlay reifiers.
- [db/overlays.rs](../../rust-executor/src/db/overlays.rs): the `perspective_overlay` table and atomic owner moves.
- [api/perspectives_ws.rs](../../rust-executor/src/api/perspectives_ws.rs): `perspective.ensureOverlay`, `perspective.overlayLinkMutations`, and owner-scoped read handlers.
- [perspective_instance/runner.rs](../../rust-executor/src/perspectives/perspective_instance/runner.rs): model-run keys include owner and both store generations.
- [perspective_snapshot.rs](../../rust-executor/src/perspective_snapshot.rs): nested overlay checkpoints and their restored ownership registry.

</details>
