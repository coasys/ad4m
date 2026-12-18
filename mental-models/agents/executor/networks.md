# Networks

A **network** (`development`, `staging`, `production`) is one set of public services: identity store, Holochain bootstrap and relay, hosting index, link server, bootstrap-store gateway, Unyt signers. `networks.json` lists them; `scripts/build-network-seeds.mjs` compiles one seed per network into `seeds/`, together with that network's language hashes; the bootstrap languages are built per network from `networks.json`. Every executor and CLI holds all three seeds; `seeds/default-network.txt` picks the default, `--network` / `AD4M_NETWORK` picks another, and each network has its own data folder. `runtime.info.network` reports the selected network and its `seedHash`; clients key caches and session tokens by that hash.

**Why:** One build must never mix data, identities or tokens of two networks, but a developer must be able to run all three on one machine.

**Parent:** [Executor](README.md)

Details (fields, sealing, hash canonicalization, regeneration, current limits): [Networks and network seeds](../../../docs-src/pages/developer-guides/networks.mdx).
