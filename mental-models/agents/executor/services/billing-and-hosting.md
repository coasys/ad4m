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
2. That handler records every Accept/Receipt — tracked or ad-hoc — as a pending settlement row in `unyt_settlements` before any conductor call, and processes it under a per-row claim no other payment waits on. The 30 s poll `check_pending_payments` retries due settlement rows in bounded batches (oldest first, with exponential backoff) and then checks the tracked `payment_requests` rows. A retried row's HF unit lookup is a read and takes no part in `ALLIANCE_CALL_LOCK`, so a cold lookup stalled in the conductor cannot delay the tracked status check of the same poll. Crediting a user, marking the settlement settled and completing a tracked request happen in one database transaction, so a restart or a redelivered signal pays at most once. That transaction re-reads the row and the tracked request itself and decides on that state: a row `settled` already adds no credit; a pending row whose request is `completed` in that same state is closed without a credit; otherwise it credits. A completed outcome writes nothing after that transaction commits, so a restore that lands while a settlement is in flight is seen by it; a failed attempt counts itself and backs off, and an ignored row is marked, in writes of their own. The row's id — the proposal or transaction id, namespaced by the network the payment arrived on — is the dedup key.
   A signal whose settlement row cannot be written (a database error) credits nothing; it stays in an in-memory buffer (`UNRECORDED_SETTLEMENTS`, at most 10 000 signals) and each poll attempts to write its row. A row written becomes a due row, eligible for the bounded retry batch; a write that fails again keeps the entry buffered. An entry leaves the buffer only once its row is written, so an entry being written still counts against the cap. The buffer does not survive a restart.
   A tracked request credits the user that holds the request's DID, resolved inside the settle transaction (`settle_incoming_payment_for_did`).
3. The transaction's counterparty is the payer's wallet address (its agent key). `get_user_by_hot_wallet_address` finds the `users` row with that address; a payment from an unknown address credits nobody.

Network and settlement:

- **MainNet is the default.** With nothing stored, the alliance DNA v1.0.1 joins MainNet (`JoiningConfig::mainnet()`). The seed, progenitor and joining-server signer are the values `GET https://1-0-0-joining.unyt.co/v1/info` publishes. That document has no network URLs. Bootstrap, relay and auth URLs are the pinned fallback unless the operator sets `AD4M_UNYT_MAINNET_BOOTSTRAP_URL`, `AD4M_UNYT_MAINNET_RELAY_URL` or `AD4M_UNYT_MAINNET_AUTH_URL`. The DNA file is pinned to a sha256 in `build.rs`.
- **Joining goes through the hosting index; the executor checks what the index relays.** The hosting index (coasys/adam-executor-index, `hosting.ad4m.dev`) holds the Unyt partner API key. A host signs up there with email (`ad4m unyt host-signup`, `verify-email`). The index asks the joining service for a proof for the executor's Unyt agent key (`runtime.unytAgentKey`) and returns the provision. The executor never calls the joining service. `runtime.unytJoin` (`unyt_join.rs`) accepts the provision only when:
  - the signer is pinned (MainNet's, or an operator-set `AD4M_UNYT_TRUSTED_SIGNERS`) and is the same key the DNA properties name;
  - the ed25519 signature over the proof data verifies;
  - the proof is for our agent key;
  - the proof is for the DNA hash that the provision's seed and properties give the **bundled** DNA, computed locally (`alliance_dna_hash`).
- **The proof does not sign network URLs.** So bootstrap, relay and auth URLs are never taken from the index. MainNet's signer gets MainNet's pinned URLs, each one replaced when the matching `AD4M_UNYT_MAINNET_*` variable is set. A test signer gets the operator's `AD4M_UNYT_BOOTSTRAP_URL` / `_RELAY_URL` / `_AUTH_URL`. A provision that names other URLs is refused.
- **Config and proof are one setting** (`unyt_joining_provision`), written after the checks. The hApp manifest, the membrane proof at install, the space override and hc-auth `/now` read it. Joins are serialized (`JOIN_LOCK`) from the plan to the end of the install and rollback. The space override is only for the Unyt DNA. It sets that DNA's bootstrap URL, relay URL, bootstrap auth and relay auth. Both auth fields are the same hc-auth material, made for that DNA and that auth server. The conductor sends the relay credential only when the relay in use is that override's relay URL and not the conductor-wide relay. Other DNAs are not given it. The older keys (`unyt_joining_config`, written by `set_joining_response`, and `unyt_membrane_proof`) are only a fallback. If the installed cell has another DNA hash, the join installs it again.
- **Settlement is HF-only.** The unit index comes from `get_global_units_details` for symbol `HF`, cached per network by DNA hash (`unyt_hf_unit_index:{dna_hash}`). Proposals write it and settlement reads only it. There is no `HOT` key and no first-value fallback; a missing HF symbol fails loudly.
- **A settlement belongs to the cell it arrived from.** At receive time the signal handler takes the DNA hash of the cell the conductor delivered the signal from (`CellId::dna_hash`) and passes it with the payload; the row records that hash as `network_id` (and its id is prefixed with it). No setting is read for this, so a stale persisted `unyt_dna_hash` during a replace-join, or a replacement between receipt and the spawned handler, cannot relabel the row.
- **A row is settled only on its own cell.** Dispatch (the signal's first attempt, the poll retry, the per-network due filter before `LIMIT`) and the HF unit index lookup compare the row's `network_id` with the alliance cell the conductor runs now, read from the conductor (`get_alliance_dna_hash_b64`), not from `unyt_dna_hash`. If they differ, or no cell is available, the row stays pending with no attempt counted; it is never handed to another cell, and an amount is never read under another network's HF unit index. A cache miss of the HF index asks the alliance role only if it is the row's cell before and after the call. The tracked-request poll likewise settles under the cell that answered `get_status`, and skips the request if the cell changed around the call.
- **A replacement generation backs the hash check.** A hash read before and after a role-addressed call cannot see an A→B→A replacement spanning it. `HolochainService::install_app` and `remove_app` are the one boundary every install or removal of the `unyt-mhot` app passes through (the Unyt service, the conductor extension's `installApp`/`removeApp` and native paths); they advance an in-memory counter (`alliance_generation`) when the mutation starts and again when it ends, also on failure. The HF lookup and the tracked-request status read the counter before the cell check and must find it unchanged after the call, or the answer is discarded as `Switched` (no attempt counted). A call that fails during a switch is a switch too: the fence is checked on the error path before the error is returned. The scope is that one app id; other apps do not move it. The counter is not persisted (a restart starts a fresh process with no call in flight).
- Upgrade scope: settlement ids are DNA-hash-prefixed. #2073 alone wrote seed-prefixed ids, but `unyt_settlements` has not shipped in any release (it is not on `dev`), so there is no seed-keyed database to upgrade and no conversion exists. A database written by an unreleased #2073 build would keep its seed rows pending forever, and a redelivered signal would record a new DNA-hash row; such a build is not a supported upgrade input.
- Limit: the zome API calls the app's alliance role, not a cell id, so the before/after check narrows but does not lock out a replacement during the call itself; an answer is then discarded and retried, not used.
- **The installed network is recorded at install.** Every install path captures the installed cell's DNA hash (`unyt_dna_hash`). It keys the space override and hc-auth material, and proposals' HF unit index. Settlements do not read it: they carry their source cell's hash (below). A stored provision for the next install moves neither.
- **The wallet RPCs are operator-only:** `runtime.unytAgentKey`, `unytJoin`, `unytStatus`, `unytWalletBalance`, `unytWalletHistory`, `unytHotAgentPubkey`, `unytSendHot`, `unytReinstallDna`.
  Access: the four that move funds or change the wallet (`unytJoin`, `unytSendHot`, `unytReinstallDna`, and `setUnytMembraneProof`, the proof route) are also local-only (an operator on this machine) and need the admin credential itself; a tokenless loopback operator is refused. The read RPCs are not local-only.
  Auth lifecycle: the hc-auth material is stored in one setting together with the DNA hash and auth server it was made for, and counts as absent for any other hash or server (or if stored before the binding existed). `unytReinstallDna` clears it; setup then asks the current auth server for new material and restarts the conductor.

Backup and restore:

- `export_all_to_json` writes the users (with `remaining_credits`) and every `unyt_settlements` row.
- **An import restores balances, the settlement ledger and the tracked payment requests as one snapshot.** When the import data has `users`, `unyt_settlements` or `payment_requests`, `import_from_json` opens one transaction, writes the snapshot's users (`INSERT OR REPLACE`), deletes every existing `unyt_settlements` and `payment_requests` row and inserts the snapshot's rows, then commits. The billing block runs before any other section of the import, so any failure in it fails the import with nothing written: a snapshot without an explicit `unyt_settlements` array (a missing section is not an empty ledger, and neither is `null`), a user row that cannot be parsed or stored (no username, no did, not an object, a `remaining_credits` that is neither a number nor null), a settlement row whose status is not one of `pending` / `settled` / `ignored` or is no string at all, or without `tx_json` / `network_id`, or a bad request row. Sections imported after the billing block log their own row errors and do not roll the billing restore back.
- Why: a mixed state pays wrongly. A local `settled` row, or a local `completed` request, over an older imported balance blocks a credit the balance does not contain (a completed request makes the poll close its settlement without a credit); a local `pending` row under an imported balance that already contains the payment credits it twice. After a restore, a payment the snapshot has as pending is settled by the poll or a redelivery, once, and its request ends completed; one the snapshot has as settled is never credited again.
- Limit: the restore is for a full billing snapshot. An export from before the settlement table existed carries balances and no ledger, so it is refused rather than restored without its dedup rows. Users that are not in the snapshot keep their balances, but lose their settlement rows and tracked requests; a payment of theirs that is redelivered after the restore would be credited again. A request whose agent cannot be resolved (a legacy row naming a user email not in the snapshot) is dropped.

Settings: `runtime.setHostRates` (operator only), `runtime.setFreeHostingEnabled` (the operator, or a grant on the main agent that holds `*`), `hosting.wallet` (refuses user sessions). A user sets its own hot-wallet address with `hosting.setHotWallet` and reads its own hosting info with `hosting.info`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/billing.rs](../../../../rust-executor/src/billing.rs): `check_compute_credits`, `bill_compute`, `bill_ai_operation`, `get_link_write_rate`.
- [rust-executor/src/holochain_service/mod.rs](../../../../rust-executor/src/holochain_service/mod.rs): `alliance_generation`, `AllianceMutation`.
- [rust-executor/src/unyt_service.rs](../../../../rust-executor/src/unyt_service.rs): alliance DNA install, `alliance_dna_hash`, proposals, `handle_signal`, `check_pending_payments`, `ALLIANCE_CALL_LOCK`.
- [rust-executor/src/unyt_join.rs](../../../../rust-executor/src/unyt_join.rs): provision authentication, `network_urls_for_signer`, the one-setting store, `join`.
- [cli/src/unyt.rs](../../../../cli/src/unyt.rs): `ad4m unyt …`, the hosting-index client.
- [rust-executor/src/api/perspectives_ws.rs](../../../../rust-executor/src/api/perspectives_ws.rs): `check_credits`, `reserve_credits`; [rust-executor/src/api/ai_ws.rs](../../../../rust-executor/src/api/ai_ws.rs): `ai_prompt` and `ai_embed` call `check_credits` before they run a model.
- [rust-executor/src/api/hosting_ws.rs](../../../../rust-executor/src/api/hosting_ws.rs): `hosting.*` RPC.
- [rust-executor/src/api/runtime_ws.rs](../../../../rust-executor/src/api/runtime_ws.rs): free hosting and host-rate RPC.
- [rust-executor/src/perspectives/perspective_instance.rs](../../../../rust-executor/src/perspectives/perspective_instance.rs): billing on link writes.
- [rust-executor/src/db.rs](../../../../rust-executor/src/db.rs): `host_rates`, `compute_log`, `payment_requests`, credits on `users`.
- [rust-executor/src/db/unyt_settlements.rs](../../../../rust-executor/src/db/unyt_settlements.rs): the `unyt_settlements` table — pending, settled and ignored HoloFuel (HF) payments, the atomic credit-and-complete settle.

</details>
