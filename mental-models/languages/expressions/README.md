# Expressions and addresses

An **expression** is data signed by an agent: `{author, timestamp, data, proof}`. An **expression URL** names it as `<language address or alias>://<expression address>`. To read it, the executor asks that language for the expression and checks the signature.

**Why:** The URL carries the address of the code that can resolve it. An executor that does not have the language can fetch it by address from the language language and check the hash; `expression.get` resolves only through a language that is already loaded. The signature lets any reader check the author without trusting the store.

**Parent:** [Languages](../README.md)

## Parts
- [Language addresses](addresses.md): how the bundle hash is computed, the five aliases (`did`, `lang`, `neighbourhood`, `perspective`, `file-storage`), and how the executor parses a URL.
- [Literal expressions](literals.md): the `literal:` URLs that carry a small value in the URL itself, with no language behind them.

<details><summary>How it works</summary>

`expression.get(url)`:

1. `LanguageController::parse_expr_url` splits the URL into language and expression address.
2. `literal:` URLs decode in Rust. Other reads use the language's `expressionGet(address)`, unless an executor cache answers first. Calls into the language run as `AgentContext::main_agent()`.
3. The agent language checks a separate in-memory cache first, keyed by language address and DID. A hit returns without the SQLite lookup in the next step. A found profile stays for up to 5 minutes; a missing profile stays for up to 60 seconds. The cache holds at most 10,000 entries and drops the least recently used. Errors are not cached. The executor verifies the proof again on each read, including a cache hit. Local profile writes invalidate the affected entries.
4. If the language says `isImmutableExpression(address)`, the executor reads the SQLite `expression` cache first, and writes to it after a fetch. A profile-cache hit never reaches this step.
5. `verify_expression_proof` sorts the keys of `data`, checks the signature and the signer's key log ([Signing and verification](../../agents/identity/signing-and-verification.md)), and sets `proof.valid` / `proof.invalid`.

`expression.create(content, language)`:

1. The executor calls `expressionCreate(content)` (or `expressionAddressOf`) in the isolate, with the caller's `AgentContext`.
2. The language signs with `agentCreateSignedExpression` and stores the expression.
3. The executor returns `<alias or address>://<address>`. For the `did` alias it returns the address alone (a DID).

**Interactions** are named actions that a language offers on one of its expressions:

| RPC | Does |
|---|---|
| `expression.interactions(url)` | lists the actions, from the language's optional `interactions` export |
| `expression.interact(url, call)` | runs one action as the caller's agent: the interaction's own `execute` (TypeScript languages) or the `expressionInteract(address, name, params)` export (Rust ALDK languages) |

The parameters must parse as JSON before the executor puts them into the call script.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/types/core.rs](../../../rust-executor/src/types/core.rs): `Expression<T>`, `ExpressionProof`, `ExpressionRef`, `LanguageRef`.
- [rust-executor/src/languages/mod.rs](../../../rust-executor/src/languages/mod.rs): `get_expression`, `verify_expression_proof`, `expression_create`, `is_immutable_expression`, `expression_interactions`, `expression_interact`.
- [rust-executor/src/languages/agent_profile_cache.rs](../../../rust-executor/src/languages/agent_profile_cache.rs): `AgentProfileCache`, `FOUND_TTL`, `NOT_FOUND_TTL`, `CAPACITY`.
- [rust-executor/src/api/expressions_ws.rs](../../../rust-executor/src/api/expressions_ws.rs): RPC `expression.get`, `getRaw`, `getMany`, `create`, `interactions`, `interact`.
- [core/src/expression/](../../../core/src/expression): SDK types and client.
- [docs-src/pages/expressions.mdx](../../../docs-src/pages/expressions.mdx): user docs.

</details>