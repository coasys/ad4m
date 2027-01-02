# Oxigraph store

Each perspective has one **Oxigraph store** (`SparqlStore`): an RDF store on RocksDB at `{data}/perspectives/{uuid}/sparql_store`. The store keeps each link as one direct triple `source predicate target`, plus an RDF 1.2 **reifier** node that carries the link's author, timestamp, proof, [link verdict](verdicts.md) and status.

**Why:** The direct triple lets plain SPARQL and model queries match data as ordinary RDF. The reifier keeps the metadata that makes a link a signed expression, without hiding the triple behind it. One store per perspective keeps perspectives independent: removing a perspective removes a directory. Each store is its own RocksDB instance, so the number of open files grows with the number of perspectives. At open, `table_cache_files` derives a cap from the SST files already in the directory: three halves of that count plus 10, at least 266 and at most 4106. `table_cache_allowance` keeps the store at 266 unless a process-wide pool can fund the extra. That pool is the soft open-file limit minus a reserve (the larger of half the limit and 8192), less the extras live stores already hold, and the store returns its extra after RocksDB has closed the store. A claim during that close still counts the extra. An unreadable limit funds nothing. The number stays until the next open. The cap limits how many SST files stay open. It does not reserve a descriptor per slot. A typical store holds about 70 SST files and about 17 fixed files. The store bounds the total of its RocksDB write-ahead log files at 256 MiB (`MAX_TOTAL_WAL_BYTES`): at the first write past that, RocksDB flushes the column families that hold the oldest log file and deletes it, so a rarely written family cannot keep every log file alive.

**Parent:** [Links and store](README.md)

<details><summary>How it works</summary>

```
<source> <predicate> <target> .                      # the data (target may be a typed literal)
<link:HASH> rdf:reifies <<( <source> <predicate> <target> )>> .
<link:HASH> ad4m:author         <did:key:…> .
<link:HASH> ad4m:timestamp      "2026-…"^^xsd:dateTime .
<link:HASH> ad4m:proofKey       "…" .
<link:HASH> ad4m:proofSignature "…" .
<link:HASH> ad4m:proofAnchor    "3" .   # only when the proof names an anchor
<link:HASH> ad4m:proofValid     true .    # true only when the verdict is valid
<link:HASH> ad4m:linkVerdict    "valid" .
<link:HASH> ad4m:person         "did:scid:…" .   # only when the link has a person
<link:HASH> ad4m:byBot          true .    # only when a bot key signed the link
<link:HASH> ad4m:status         "Shared" .
<link:HASH> ad4m:wireTarget     "…" .   # only when the signed target differs from the stored term
<link:HASH> ad4m:wireTimestamp  "…" .   # only when the signed time text differs from the usual one
```

The facts have the RDF type of their value, so a query compares the time as an instant, the author as an IRI, and `proofValid` and `byBot` as booleans ([facts.rs](../../../rust-executor/src/perspectives/sparql_store/facts.rs)). The store keeps an instant, not its text: a read gives it as UTC with milliseconds (`…Z`), or gives `wireTimestamp` when the link was signed over another text.

A `Local` link is not in this store but in the **private store** of the agent that stores it, `{data}/perspectives/{uuid}/private/{agent-key}/sparql_store` (the key is a filesystem-safe hash of the DID, which a meta file holds). It has the same layout. A read made for an agent runs on one dataset over the shared store and that agent's private store (`overlay.rs`: a union of the two); a read without an agent sees the shared store only. Removing a perspective, a flush and a snapshot cover its private stores.

On a main-key change, `move_private` checkpoints a disk store only when the registry holds its sole writer handle. The new DID cannot create a competing private store during the move or while the move is pending in that registry. A busy store stays under the old DID and re-key reports the incomplete move; the next unlock retries it. After a successful move, a caller still using the old DID cannot reopen that private store in the same registry.

The store **admits** a link by graph. A link whose `proofValid` is `true` has its triple and reifier in the default graph. Any other link (a verdict of `invalid`, `cantCheck` or `flagged`) has them in the named graph `ad4m://graph/unadmitted`. Ordinary reads use the physical default graph unless widened. A re-check that changes a link's verdict moves its quads between the two graphs in the write transaction. No client query gets the unadmitted graph, by name or through a graph variable. Reads that must reach a link whatever its verdict (looking one up to remove or update it, a re-check, an export) get a dataset whose default graph also holds that graph (`SparqlStore::with_unadmitted`). The graph `ad4m://graph/local` is the default graph of the caller's private store. The graph `ad4m://graph/view` is the default graph of both stores, also in a read of the private store alone; a model query of `linkStatus: local` tests class membership in it ([Model queries](../querying/model-queries.md)).

The store holds no RDF graph derived from the links: a class, a current value and an order come from a query over the links ([Model queries](../querying/model-queries.md)). Beside the links it keeps only the scope index, ordered member lists outside the RDF data that a link write and a bulk import update ([scope index](../querying/model-queries.md)). The store's format version is `4` (the `AD4M_FORMAT` file); a store of an older version is refused at open.

1. `HASH` is SHA-256 over author, source, predicate, normalized target and timestamp (`make_reifier_iri`). The same link written twice lands on the same reifier. The second write replaces the status and other annotations, but writes the proof (key, signature, anchor, `wireTarget`) only when none is stored or when the stored one is not `valid` and the new one is (`proof_write`). The same proof again writes the judgement (`proofValid`, verdict, person), except that `cantCheck` does not replace a stored `valid`. A `valid` proof is never replaced. A `receipt:HASH` node in the graph `ad4m://receipts` holds when the store first received a proof whose signature holds (`ad4m:receivedAt`). A removal of the link keeps it.
2. `literal:string|number|boolean|json:` targets become typed RDF literals (`target_to_storage_term`). `wireTarget` keeps the exact signed string when the stored form differs, so the signature still verifies.
3. The store refuses a link whose predicate is `rdf:reifies` or starts with `ad4m://ontology/` or `ad4m://system/` (`is_link_metadata`): such a link would add or delete a fact on another link's reifier. Reads skip such triples as metadata.
4. A writer mutex serializes link transactions across clones of the store; reads use snapshots. `reload` replaces all links in one transaction, so a failed reload keeps the old ones.
5. Opening (`perspectives::open_perspective`; the start-up opens the shared perspectives, a private one opens when something first asks for it through `get_perspective`, because an open store costs memory and a closed one only disk): open the store and the private stores in its folder (`table_cache_allowance` sets `max_open_files` from the SST files and the process fd pool), run `migrate_links_from_rusqlite_to_sparql` (moves links held in SQLite rows into the store), remove links in the metadata vocabulary that the store holds (`purge_link_metadata_links`; a perspective whose sweep fails does not open), give a link verdict to links stored without one (`migrate_link_verdicts`), then register the instance and start it.
6. Hosted executors with `wallet_backend = "shared"` restore `{data}/perspectives/` from a tar.gz snapshot at startup and upload new snapshots periodically (`perspective_snapshot.rs`). The backup copies the folder of a closed perspective, with its private stores, and checkpoints an open one. Other executors have no automatic backup of their stores; `runtime.exportData` exports the links of one perspective as the caller sees it: the shared links and the caller's own `local` links. The file does not name the caller. So a restore with `runtime.importData` names the `owner` of the `local` links, an agent of this executor, and their private store gets them; the signer of a `local` link need not be the agent that stored it. A file with a `local` link and no `owner` is refused.

</details>

<details><summary>Where in the code</summary>

- [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): `table_cache_files`, `table_cache_allowance`, `SparqlStore::new`, `add_link`, `remove_link`, `add_remote_link`, `remove_remote_link`, `proof_write`, `rejudge_link`, `received_at`, `migrate_link_verdicts`, `is_link_metadata`, `purge_link_metadata_links`, `insert_link_triples`, `query_links`, `query_links_top_n_by_timestamp`, `query_arbitrary`, `validate_readonly_query`, `decorated_links_query`, `backup`, `reload`.
- [perspectives/sparql_store/private.rs](../../../rust-executor/src/perspectives/sparql_store/private.rs): `PrivateStores`, the per-agent stores and their layout. [overlay.rs](../../../rust-executor/src/perspectives/sparql_store/overlay.rs): the dataset over shared plus private. `SparqlStore::view_for`, `shared_only`, `with_unadmitted`, `private_only`, `for_query`.
- [perspectives/sparql_store/facts.rs](../../../rust-executor/src/perspectives/sparql_store/facts.rs): `fact_term`, `fact_text`, `timestamp_literal`, `signed_timestamp_annotation`.
- [perspectives/migration.rs](../../../rust-executor/src/perspectives/migration.rs): `migrate_links_from_rusqlite_to_sparql`.
- [perspectives/mod.rs](../../../rust-executor/src/perspectives/mod.rs): `set_app_data_path`, `initialize_from_db`, `open_perspective`, `sweep_link_metadata`.
- [perspective_snapshot.rs](../../../rust-executor/src/perspective_snapshot.rs): `create_snapshot`, `restore_perspectives` (startup), `restore_snapshot`, `backup_perspectives`, `spawn_periodic_backup`.
- [perspectives/memory_diagnostics.rs](../../../rust-executor/src/perspectives/memory_diagnostics.rs): periodic memory stats per store.

</details>
