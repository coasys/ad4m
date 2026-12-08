# Billing and hosting

**Billing** charges **compute credits** to managed agents for link writes and AI calls. Credits sit on the agent's `users` row, found by DID, and every charge goes into `compute_log`. **Hosting** is the executor's offer to managed agents: **host rates** per operation, a hot wallet, and credit top-ups paid through the **Unyt** DNA on the [Holochain service](holochain.md). **Free hosting** is on by default, and then nothing is billed. The Unyt DNA joins **HoloFuel MainNet** by default.

**Why:** A hosted executor serves many managed agents on the operator's hardware and AI keys. Billing makes that cost visible and bounded per agent. Free hosting as the default means a personal executor never bills. Payments use a Holochain currency DNA, so they need no payment provider.

**Parent:** [Executor services](README.md)

<details><summary>How it works</summary>

Charging a link write:

1. Before the write, `check_compute_credits(did)` allows it when free hosting is on, the agent has free access, or credits > 0.
2. After the write, `bill_compute(did, amount, operation, summary)` deducts and logs (`deduct_credits_and_log`).
3. Only managed agents are billed. `add_link` and the other write paths call billing only when `AgentContext::managed_did()` is set. The RPC checks (`check_credits`, `reserve_credits`) allow a caller without a managed agent before they read the free-hosting flag. A flag that cannot be read refuses the call.

Only local link writes (`add_link`, `add_links`, `link_mutations`, `update_link`), the AI handlers and the OpenAI-compatible routes bill. Links that arrive from link languages, Holochain gossip, SFU media and language `httpFetch` are not billed.

| Operation | Amount |
|---|---|
| link write | `host_rates["link write"]`, default 0.25 |
| AI call (`bill_ai_operation`) | units × `host_rates[model name]`; 0 if the model has no price |

Top-up:

1. Unyt signals from the alliance cell go to `unyt_service::handle_signal`.
2. That handler records every Accept/Receipt — tracked or ad-hoc — as a pending settlement row in `unyt_settlements` before any conductor call, and processes it under a per-row claim no other payment waits on. The 30 s poll `check_pending_payments` retries due settlement rows in bounded batches (oldest first, with exponential backoff) and then checks the tracked `payment_requests` rows. Crediting a user, marking the settlement settled and completing a tracked request happen in one database transaction, so a restart or a redelivered signal pays at most once; the row's id — the proposal or transaction id, namespaced by the network the payment arrived on — is the dedup key.
3. The transaction's counterparty is the payer's wallet address (its agent key). `get_user_by_hot_wallet_address` finds the `users` row with that address; a payment from an unknown address credits nobody.

Network and settlement:

- **MainNet is the default.** With nothing stored, the alliance DNA v1.0.1 joins MainNet (`JoiningConfig::mainnet()`). The seed, progenitor and joining-server signer are the values `GET https://1-0-0-joining.unyt.co/v1/info` publishes. That document has no network URLs. Bootstrap, relay and auth URLs are the pinned fallback unless the operator sets `AD4M_UNYT_MAINNET_BOOTSTRAP_URL`, `AD4M_UNYT_MAINNET_RELAY_URL` or `AD4M_UNYT_MAINNET_AUTH_URL`. The DNA file is pinned to a sha256 in `build.rs`.
- **Joining goes through the hosting index; the executor checks what the index relays.** The hosting index (coasys/adam-executor-index, `hosting.ad4m.dev`) holds the Unyt partner API key. A host signs up there with email (`ad4m unyt host-signup`, `verify-email`). The index asks the joining service for a proof for the executor's Unyt agent key (`runtime.unytAgentKey`) and returns the provision. The executor never calls the joining service. `runtime.unytJoin` (`unyt_join.rs`) accepts the provision only when:
  - the signer is pinned (MainNet's, or an operator-set `AD4M_UNYT_TRUSTED_SIGNERS`) and is the same key the DNA properties name;
  - the ed25519 signature over the proof data verifies;
  - the proof is for our agent key;
  - the proof is for the DNA hash that the provision's seed and properties give the **bundled** DNA, computed locally (`alliance_dna_hash`).
- **The proof does not sign network URLs.** So bootstrap, relay and auth URLs are never taken from the index. MainNet's signer gets MainNet's pinned URLs, each one replaced when the matching `AD4M_UNYT_MAINNET_*` variable is set. A test signer gets the operator's `AD4M_UNYT_BOOTSTRAP_URL` / `_RELAY_URL` / `_AUTH_URL`. A provision that names other URLs is refused.
- **Config and proof are one setting** (`unyt_joining_provision`), written after the checks. The hApp manifest, the membrane proof at install, the space override and hc-auth `/now` read it. The space override is only for the Unyt DNA. It sets that DNA's bootstrap URL, relay URL, bootstrap auth and relay auth. Both auth fields are the same hc-auth material, made for that DNA and that auth server. The conductor sends the relay credential only when the relay in use is that override's relay URL and not the conductor-wide relay. Other DNAs are not given it. The older keys (`unyt_joining_config`, written by `set_joining_response`, and `unyt_membrane_proof`) are only a fallback. If the installed cell has another DNA hash, the join installs it again.
- **Settlement is HF-only.** The unit index comes from `get_global_units_details` for symbol `HF`, cached per network by DNA hash (`unyt_hf_unit_index:{dna_hash}`). Proposals write it and settlement reads only it. There is no `HOT` key and no first-value fallback; a missing HF symbol fails loudly.
- **A settlement belongs to the network it arrived on.** Its row records that network, and a retry under a different network never reinterprets the amount under that network's HF unit index: the row stays pending and settles only when its own network is installed again.
- **The installed network is recorded at install.** Every install path captures the installed cell's DNA hash (`unyt_dna_hash`). Settlement ids, the HF unit index cache and the retry's network check read that hash, not the joining config, so a stored provision for the next install cannot move the payments of the cell that is installed now.
- **The wallet RPCs are operator-only:** `runtime.unytAgentKey`, `unytJoin`, `unytStatus`, `unytWalletBalance`, `unytWalletHistory`, `unytHotAgentPubkey`, `unytSendHot`, `unytReinstallDna`.
  Access: the four that move funds or change the wallet (`unytJoin`, `unytSendHot`, `unytReinstallDna`, and `setUnytMembraneProof`, the proof route) are also local-only (an operator on this machine) and need the admin credential itself; a tokenless loopback operator is refused. The read RPCs are not local-only.
  Auth lifecycle: the hc-auth material is stored in one setting together with the DNA hash and auth server it was made for, and counts as absent for any other hash or server (or if stored before the binding existed). `unytReinstallDna` clears it; setup then asks the current auth server for new material and restarts the conductor.

Settings: `runtime.setHostRates` (operator only), `runtime.setFreeHostingEnabled` (the operator, or a grant on the main agent that holds `*`), `hosting.wallet` (refuses user sessions). A user sets its own hot-wallet address with `hosting.setHotWallet` and reads its own hosting info with `hosting.info`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/billing.rs](../../../../rust-executor/src/billing.rs): `check_compute_credits`, `bill_compute`, `bill_ai_operation`, `get_link_write_rate`.
- [rust-executor/src/unyt_service.rs](../../../../rust-executor/src/unyt_service.rs): alliance DNA install, `alliance_dna_hash`, proposals, `handle_signal`, `check_pending_payments`, `ALLIANCE_CALL_LOCK`.
- [rust-executor/src/unyt_join.rs](../../../../rust-executor/src/unyt_join.rs): provision authentication, `network_urls_for_signer`, the one-setting store, `join`.
- [cli/src/unyt.rs](../../../../cli/src/unyt.rs): `ad4m unyt …`, the hosting-index client.
- [rust-executor/src/api/perspectives_ws.rs](../../../../rust-executor/src/api/perspectives_ws.rs): `check_credits`, `reserve_credits`; [rust-executor/src/api/ai_ws.rs](../../../../rust-executor/src/api/ai_ws.rs): `ai_prompt` and `ai_embed` call `check_credits` before they run a model.
- [rust-executor/src/api/hosting_ws.rs](../../../../rust-executor/src/api/hosting_ws.rs): `hosting.*` RPC.
- [rust-executor/src/api/runtime_ws.rs](../../../../rust-executor/src/api/runtime_ws.rs): free hosting and host-rate RPC.
- [rust-executor/src/perspectives/perspective_instance.rs](../../../../rust-executor/src/perspectives/perspective_instance.rs): billing on link writes.
- [rust-executor/src/db.rs](../../../../rust-executor/src/db.rs): `host_rates`, `compute_log`, `payment_requests`, credits on `users`.
- [rust-executor/src/db/unyt_settlements.rs](../../../../rust-executor/src/db/unyt_settlements.rs): the `unyt_settlements` table — pending, settled and ignored mHOT payments, the atomic credit-and-complete settle.

</details>
