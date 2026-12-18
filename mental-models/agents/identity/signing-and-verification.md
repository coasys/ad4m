# Signing and verification

The executor signs an **expression** as an agent. It hashes the data and the timestamp with SHA-256 and signs the hash with the agent's Ed25519 key. The result is `Expression { author, timestamp, data, proof }`. Any executor checks the **expression proof** against the signing key, and against a key log that lists that key. An **entanglement proof** links the main agent's DID to another key, such as a device key or a Holochain agent key.

**Why:** Every link and expression carries its author and a proof. Data that arrives through any language can therefore be checked where it arrives. The receiving executor computes the `valid` verdict itself and ignores the sender's.

**Parent:** [Identity](README.md)

<details><summary>How it works</summary>

1. `create_signed_expression(data, ctx)` builds the expression:

   | Field | Value |
   |---|---|
   | hash (not stored) | `SHA-256(serde_json(data) ‖ timestamp_rfc3339_millis)` |
   | `proof.signature` | `hex(sign_for_context(hash, ctx))` |
   | `author` | `did_for_context(ctx)` |
   | `proof.key` | `signing_key_id_for_context(ctx)` |

   The hash covers `serde_json::to_vec(data)`. The ops that language code calls sort JSON keys first (`sort_json_value`). Rust callers hash their structs in field order, so the signed bytes follow the field order of Rust types such as `Link`. When an identity log lists the agent's key as a device key, its link also carries `proof.anchor`, and the signature covers `coasys:link` `{data, timestamp, anchor}` instead of that hash (`create_signed_link`, [Link verdicts](../../perspectives/links/verdicts.md)).

2. `sign_string_hex_for_context(text, ctx)` hashes the text with SHA-256, then signs. `agent.sign` uses it (`AgentSignature`), and so do entanglement proofs.
3. `verify(expr)` checks the signature under the author's `did:key` and judges that key against its key log (`identity::check_signed`); it answers `true` only for a `valid` [link verdict](../../perspectives/links/verdicts.md). `verify_or_false` logs a malformed proof and answers `false`. `verify_by(expr, did)` checks the signature under the `did:key` `did` instead of the author, once the caller knows that `did` signs for the author.
4. `LanguageController::verify_expression_proof` picks the check by author. A `did:scid` author counts only on a profile from the agent language with its `proof.record`: `identity::verify_expression` checks that the key is valid at the record's anchor, up to the trusted seq; with no identity module the answer is `false`. Every other author goes to `verify`, after the executor reads the signer's key log ([Person identity](person-identity/README.md)).
5. RPC `agent.sign` signs as `ctx.acts_as()`. A user session signs as its managed agent, never as the main agent.
6. Language code signs through the ops in `agent_extension.rs` ([Language isolates](../../languages/runtime/isolates.md)), as the agent of the call they run in (its call token, `CallAgent`). `agent_create_signed_expression_for_user(email, data)` refuses unless that call runs for that user. `agent_open_sealed` opens a sealed box sealed to that agent with the X25519 form of its Ed25519 secret, inside the executor, and returns only the plaintext.

Entanglement proofs (`EntanglementProof`) are for the main agent only. The handlers refuse user sessions, and `sign_device_key` signs with the main key (`sign_string_hex`):

1. `agent.entanglementProofPreflight` signs a device key with the main key.
2. The caller adds the reverse signature.
3. `agent.addEntanglementProofs` stores the proof in SQLite (`Ad4mDb`).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/agent/mod.rs](../../../rust-executor/src/agent/mod.rs): `create_signed_expression`, `sign_for_context`, `sign_string_hex_for_context`, `AgentSignature`.
- [rust-executor/src/agent/signatures.rs](../../../rust-executor/src/agent/signatures.rs): `hash_data_and_timestamp`, `hash_message`, `signature_holds`, `verify`, `verify_by`, `verify_or_false`, `verify_string_signed_by_did`.
- [rust-executor/src/languages/mod.rs](../../../rust-executor/src/languages/mod.rs): `LanguageController::verify_expression_proof`. [rust-executor/src/identity/resolver.rs](../../../rust-executor/src/identity/resolver.rs): `verify_expression`.
- [rust-executor/src/js_core/agent_extension.rs](../../../rust-executor/src/js_core/agent_extension.rs): `agent_sign`, `agent_open_sealed`, `agent_create_signed_expression`, `agent_create_signed_expression_for_user`.
- [rust-executor/src/agent/sealed_box.rs](../../../rust-executor/src/agent/sealed_box.rs): `SealedBox`, `open_sealed_for_context`.
- [rust-executor/src/js_core/agent_extension.rs](../../../rust-executor/src/js_core/agent_extension.rs): `CallAgent`, `register_call_agent`, `agent_call_token`.
- [rust-executor/src/entanglement_service/mod.rs](../../../rust-executor/src/entanglement_service/mod.rs): `sign_device_key`, `generate_holochain_proof`.
- [rust-executor/src/api/agent_ws.rs](../../../rust-executor/src/api/agent_ws.rs): `agent.sign`, `agent.*EntanglementProofs`, `link_expression_input_to_decorated`.

</details>
