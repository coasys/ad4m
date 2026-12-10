# Billing and hosting

**Billing** charges **compute credits** to managed agents for link writes and AI calls. Credits sit on the agent's `users` row, found by DID. `bill_compute` writes each charge into `compute_log`. `reserve_credits` deducts and writes no row. **Hosting** is the executor's offer to managed agents: **host rates** per operation, a hot wallet, and credit top-ups paid through the **Unyt** DNA on the [Holochain service](holochain.md). **Free hosting** is on by default, and then nothing is billed. The Unyt DNA joins **HoloFuel MainNet** by default.

**Why:** A hosted executor serves many managed agents on the operator's hardware and AI keys. Billing makes that cost visible and bounded per agent. Free hosting as the default means a personal executor never bills. Payments use a Holochain currency DNA, so they need no payment provider.

**Parent:** [Executor services](README.md)

<details><summary>How it works</summary>

Charging a link write has two deductions. Both run only for a managed agent. Free hosting, or free access on that agent, skips both.

1. `bill_compute` deducts the host rate and writes a `compute_log` row (`deduct_credits_and_log`). `add_link` and `update_link` do this for one link. `add_links` does it when the write is not in a batch. `link_mutations` does it for additions only. `check_compute_credits` runs before the write and allows it when free hosting is on, the agent has free access, or credits > 0.
2. `reserve_credits` deducts `DEFAULT_LINK_WRITE` (0.25) through `deduct_agent_credits_if_available` and writes no `compute_log` row. These methods call it after the write: `perspective.addLink` (one), `perspective.addLinks` (each addition; the handler calls `link_mutations`), `perspective.linkMutations` (each addition and each removal), `perspective.addLinkExpression` (one; it does not call `bill_compute`), `perspective.mutate` (each completed op), `perspective.runInterpretation` and `perspective.runInterpretationWithHarness` (each base). `perspective.updateLink` does not call `reserve_credits`.

The RPC checks (`check_credits`, `reserve_credits`) allow a caller without a managed agent before they read the free-hosting flag. A flag that cannot be read refuses the call. AI handlers and the OpenAI-compatible routes also bill, through `bill_compute`. Links that arrive from link languages, Holochain gossip, SFU media and language `httpFetch` are not billed.

| Operation | Amount |
|---|---|
| link write (`bill_compute`) | `host_rates["link write"]`, default 0.25, one `compute_log` row |
| link write (`reserve_credits`) | `DEFAULT_LINK_WRITE`, 0.25, no `compute_log` row |
| AI call (`bill_ai_operation`) | units × `host_rates[model name]`; 0 if the model has no price |

Top-up:

1. Unyt signals from the alliance cell go to `unyt_service::handle_signal`.
2. That handler records every Accept/Receipt — tracked or ad-hoc — as a pending settlement row in `unyt_settlements` before any conductor call, and processes it under a per-row claim no other payment waits on. The 30 s poll `check_pending_payments` retries due settlement rows in bounded batches (oldest first, with exponential backoff) and then checks the tracked `payment_requests` rows. A retried row's HF unit lookup is a read and takes no part in `ALLIANCE_CALL_LOCK`, so a cold lookup stalled in the conductor cannot delay the tracked status check of the same poll. Crediting a user, marking the settlement settled and completing a tracked request happen in one database transaction, so a restart or a redelivered signal pays at most once. That transaction re-reads the row and the tracked request itself and decides on that state: a row `settled` already adds no credit; a pending row whose request is `completed` in that same state is closed without a credit; otherwise it credits. A completed outcome writes nothing after that transaction commits, so a restore that lands while a settlement is in flight is seen by it; a failed attempt counts itself and backs off, and an ignored row is marked, in writes of their own. The row's id — the proposal or transaction id, namespaced by the network the payment arrived on — is the dedup key.
   A signal whose settlement row cannot be written (a database error) credits nothing; it stays in an in-memory buffer (`UNRECORDED_SETTLEMENTS`, at most 10 000 signals) and each poll attempts to write its row. A row written becomes a due row, eligible for the bounded retry batch; a write that fails again keeps the entry buffered. An entry leaves the buffer only once its row is written, so an entry being written still counts against the cap. The buffer does not survive a restart.
   A tracked request credits the user that holds the request's DID, resolved inside the settle transaction (`settle_incoming_payment_for_did`).
3. The transaction's counterparty is the payer's wallet address (its agent key). `get_user_by_hot_wallet_address` finds the `users` row with that address; a payment from an unknown address credits nobody.

Network and settlement:

- **MainNet is the default.** With nothing stored, the alliance DNA v1.0.1 joins MainNet (`JoiningConfig::mainnet()`, the values `GET https://1-0-0-joining.unyt.co/v1/info` publishes). The DNA file is pinned to a sha256 in `build.rs`.
- **The joining data is persisted config.** Network seed, progenitor and joining-server keys, and the bootstrap, relay and auth URLs come from a joining-service response (`roles.alliance.dna_modifiers` + `network_config`). `set_joining_response` stores them in the `unyt_joining_config` setting. The hApp manifest, the space override and hc-auth `/now` read that config. The MainNet values themselves are compiled in as the default: `JoiningConfig::mainnet()` holds the MainNet network seed, the progenitor and joining-server keys and the bootstrap, relay and auth URLs. The stored config names the network of the NEXT install. `set_joining_response` has no deployed caller, so the config is MainNet.
- **Settlement is HF-only.** The unit index comes from `get_global_units_details` for symbol `HF`, cached per network seed (`unyt_hf_unit_index:{seed}`). Proposals write it and settlement reads only it. There is no `HOT` key and no first-value fallback; a missing HF symbol fails loudly.
- **A settlement belongs to the network it arrived on.** Its row records that network, and a retry under a different network never reinterprets the amount under that network's HF unit index: the row stays pending and settles only when its own network is installed again.
- **The installed network is recorded at install.** A successful install stores the seed it installed with in `unyt_installed_network_seed` (`installed_network_seed()`). Settlement ids, the HF unit index cache and the retry's network check read that seed, not the joining config, so a config change before a reinstall cannot move the payments of the cell that is installed now. An installed app without this key keeps its cell: at startup the seed is read from that cell's DNA modifiers and stored, so its payments are labelled with the network that cell runs on. `installed_network_seed()` returns the joining config's seed whenever it cannot read a nonempty stored seed (no backfill ran, or its write failed); it does not look at the cell itself.

Backup and restore:

- `export_all_to_json` writes the users (with `remaining_credits`) and every `unyt_settlements` row.
- **An import restores balances, the settlement ledger and the tracked payment requests as one snapshot.** When the import data has `users`, `unyt_settlements` or `payment_requests`, `import_from_json` opens one transaction, writes the snapshot's users (`INSERT OR REPLACE`), deletes every existing `unyt_settlements` and `payment_requests` row and inserts the snapshot's rows, then commits. The billing block runs before any other section of the import, so any failure in it fails the import with nothing written: a snapshot without an explicit `unyt_settlements` array (a missing section is not an empty ledger, and neither is `null`), a user row that cannot be parsed or stored (no username, no did, not an object, a `remaining_credits` that is neither a number nor null), a settlement row whose status is not one of `pending` / `settled` / `ignored` or is no string at all, or without `tx_json` / `network_id`, or a bad request row. Sections imported after the billing block log their own row errors and do not roll the billing restore back.
- Why: a mixed state pays wrongly. A local `settled` row, or a local `completed` request, over an older imported balance blocks a credit the balance does not contain (a completed request makes the poll close its settlement without a credit); a local `pending` row under an imported balance that already contains the payment credits it twice. After a restore, a payment the snapshot has as pending is settled by the poll or a redelivery, once, and its request ends completed; one the snapshot has as settled is never credited again.
- Limit: the restore is for a full billing snapshot. An export from before the settlement table existed carries balances and no ledger, so it is refused rather than restored without its dedup rows. Users that are not in the snapshot keep their balances, but lose their settlement rows and tracked requests; a payment of theirs that is redelivered after the restore would be credited again. A request whose agent cannot be resolved (a legacy row naming a user email not in the snapshot) is dropped.

Settings: `runtime.setHostRates` (operator only), `runtime.setFreeHostingEnabled` (the operator, or a grant on the main agent that holds `*`), `hosting.wallet` (refuses user sessions). A user sets its own hot-wallet address with `hosting.setHotWallet` and reads its own hosting info with `hosting.info`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/billing.rs](../../../../rust-executor/src/billing.rs): `check_compute_credits`, `bill_compute`, `bill_ai_operation`, `get_link_write_rate`.
- [rust-executor/src/unyt_service.rs](../../../../rust-executor/src/unyt_service.rs): alliance DNA install, proposals, `handle_signal`, `check_pending_payments`, `ALLIANCE_CALL_LOCK`.
- [rust-executor/src/api/perspectives_ws.rs](../../../../rust-executor/src/api/perspectives_ws.rs): `check_credits`, `reserve_credits`; [rust-executor/src/api/ai_ws.rs](../../../../rust-executor/src/api/ai_ws.rs): `ai_prompt` and `ai_embed` call `check_credits` before they run a model.
- [rust-executor/src/api/hosting_ws.rs](../../../../rust-executor/src/api/hosting_ws.rs): `hosting.*` RPC.
- [rust-executor/src/api/runtime_ws.rs](../../../../rust-executor/src/api/runtime_ws.rs): free hosting and host-rate RPC.
- [rust-executor/src/perspectives/perspective_instance.rs](../../../../rust-executor/src/perspectives/perspective_instance.rs): billing on link writes.
- [rust-executor/src/db.rs](../../../../rust-executor/src/db.rs): `host_rates`, `compute_log`, `payment_requests`, credits on `users`.
- [rust-executor/src/db/unyt_settlements.rs](../../../../rust-executor/src/db/unyt_settlements.rs): the `unyt_settlements` table — pending, settled and ignored HoloFuel (HF) payments, the atomic credit-and-complete settle.

</details>
