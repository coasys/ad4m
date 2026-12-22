# Managed agents

A **managed agent** is an agent that the executor hosts for a **user account** in **multi-user mode**. It has its own DID and its own key in the executor's wallet; `AgentContext::Managed { did }` names it. The user account (`users` row: email, DID, password hash) is only the login. The email resolves to the DID at sign-up, at login and where an RPC parameter names a user. Sessions, perspective ownership, billing and notifications use the DID. A managed agent is an account on the executor: the executor holds its key (in a local wallet, under the operator's passphrase), and the key has no export ([Wallet and keys](../identity/wallet-and-keys.md)). Entanglement proofs are for the main agent only.

**Why:** A host can serve people who run no executor, with the same code that serves the main agent. Everything is keyed by DID, so one name identifies an agent in every place, and the email stays out of signed data.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

1. The operator turns on multi-user mode (`enable_multi_user` at start, or `user.setMultiUserEnabled`). Anonymous callers then get sign-up, login and verify capabilities ([Capabilities](../access/capabilities.md)).
2. `user.create { email, password }` calls `user_management::create_user`. Where the operator chose a host sign-up policy of `no_one` or `by_invite`, a caller who is not the operator is refused (`signups-closed`), and one past 10 new sign-ups an hour from its address (`rate-limited`): a person joins such a host with `host.join` ([Tenants](tenants.md)). With `anyone`, or with no policy chosen, the call is open. It creates a wallet key named by the new DID (by the email on a shared wallet). A local wallet saves the keystore when the operator passphrase is held. It adds the `users` row (Argon2 hash). The handler then stores an empty profile, publishes it to the agent language and emails a sign-up code.
3. `user.login { email, password }`, or `user.verifyEmail { email, code }` after a code mail, calls `generate_user_jwt`. It issues a **user token**: a JWT with `sub` = the DID, valid 180 days. Its grant is minted auto-approved on the managed agent, with `get_user_default_capabilities()` ([App grants](../access/app-grants.md)). The user lists and revokes it like an app's. A [key login](../identity/key-login.md) also opens a session on the agent.
4. Each connection with that token opens a `Session` with `Principal::Agent(Managed { did })`, while the grant holds and the wallet holds the DID's key ([Sessions](../access/sessions.md)).
5. Handlers act as `ctx.acts_as()`. Perspectives that the user creates get `owner = DID`, and the guards of the `perspective.*` methods let a user reach only perspectives it owns (`Owns { Perspective }`, [Access checks](../access/checks.md)). Each language has one runtime per executor, shared by every agent. Expression writes and interactions pass `ctx` with the language call, and the language code signs as that agent. A Holochain call in a language that is not a system language goes to a user cell of that agent. A system language stays on the main agent's app ([Holochain service](services/holochain.md)). Link-language calls (commit, sync, render, signals) run as the main agent ([Identity](../identity/README.md)).
6. Calls on the executor itself refuse user sessions (`Guard::Executor`, `Guard::Operator`).
7. A person who joins with a `did:scid` identity gets a managed agent too, as a [tenant](tenants.md).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/user_management.rs](../../../rust-executor/src/user_management.rs): `create_user`, `init_user_profile`, `login_user`, `signup_user`, `request_login_code`, `verify_and_login`, `generate_user_jwt`, `import_user_from_shared_db`.
- [rust-executor/src/api/users_ws.rs](../../../rust-executor/src/api/users_ws.rs): `user.*` RPC methods.
- [rust-executor/src/agent/mod.rs](../../../rust-executor/src/agent/mod.rs): `AgentContext::Managed`, `create_managed_agent_key`, `did_for_email`, `email_for_did`, `managed_agent_for_email`, `wallet_key_for_did`.
- [rust-executor/src/helpers.rs](../../../rust-executor/src/helpers.rs): `can_access_perspective_with_did`.
- [rust-executor/src/email_service.rs](../../../rust-executor/src/email_service.rs): verification mails (SMTP).
- [rust-executor/src/agent/capabilities/defs.rs](../../../rust-executor/src/agent/capabilities/defs.rs): `get_user_default_capabilities`.
- [docs-src/pages/multi-user.mdx](../../../docs-src/pages/multi-user.mdx).

</details>
