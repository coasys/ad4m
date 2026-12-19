# Networks

A **network** (`development`, `staging`, `production`, `local`) is one set of public services: identity store, Holochain bootstrap and relay, hosting index, link server, bootstrap-store gateway, Unyt signers, and the agents that sign its languages. `networks.json` lists them; `scripts/build-network-seeds.mjs` compiles one seed per network into `seeds/`, together with that network's own bootstrap-language hashes (the same sources built per network, so no two networks share a language). `local` names only loopback services and uses the plain-JS languages of `bootstrap-languages/local`. Every executor and CLI holds every seed; `seeds/default-network.txt` picks the default, `--network` / `AD4M_NETWORK` picks another, and each network has its own data folder. `runtime.info.network` reports the selected network and its `seedHash`; clients key caches and session tokens by that hash. Before `runtime.info` answers, the TypeScript mirror reads the remembered seed's cache (a display shortcut, not a check); a token is sent only after the live seed was read, on a separate anonymous socket (a known limit: the token goes on a second socket). `runtime.info` is open, so its URLs never carry credentials.

**Why:** One build must never mix data, identities or tokens of two networks, but a developer must be able to run every network on one machine, and one network's seed must never resolve another network's languages.

**Parent:** [Executor](README.md)

Details (fields, sealing, hash canonicalization, regeneration, current limits): [Networks and network seeds](../../../docs-src/pages/developer-guides/networks.mdx).
