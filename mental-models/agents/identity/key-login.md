# Key login

A **key login** opens a session with a device key of a person's identity ([Person identity](person-identity/README.md)). The app signs a statement that holds a one-use challenge of the executor, and `user.loginWithKey` mints a grant that stays bound to that key.

**Why:** The key is the proof, so the app needs no password and no admin credential. The binding ties the session to the key log: when the key stops being valid, the session ends. The signed statement names the executor and the origin that the app connects to, so it opens a session on that executor only.

**Parent:** [Identity](README.md)

<details><summary>How it works</summary>

```
app                                  executor
 ├─ user.sessionChallenge ─────────► challenge (one use, 60 s), executor DID
 │  signs the statement under coasys:session
 ├─ user.loginWithKey ─────────────► checks ─► role ─► grant (1 h) and token
 └─ user.renewSession ─────────────► same grant, one more hour, new token
```

1. The executor limits the open challenges per caller address and in total. A key session has its own slot for its renewal challenge.
2. The executor checks a login in order: the challenge (used up, also when a later check fails), the statement (`KeyStatement`, from a native app), the executor DID, the time (within 2 minutes), the **audience** (the origin), the signature and the key. The key must be a device key of the named log (a master key too, for a web statement only), valid at the trusted seq, without the bot mark, in a log read at most 5 minutes ago.
3. The accepted audiences (`Audiences`):

| Executor | Audiences |
|---|---|
| `public_origins` set ([Executor config](../executor/config.md)) | those origins |
| not set, loopback listener only | its own loopback origins on the API port |
| not set, network listener (TLS, or `localhost` off) | none: it refuses key login |

4. The role:

| The statement's identity | Session |
|---|---|
| the operator record's (native statements only; a web login never gets the operator role) | the [operator](../access/operator-and-main-agent.md) |
| a local agent speaks for it, with its own valid device key (the main agent first) | a grant on that agent, with the capabilities the app names ([Capabilities](../access/capabilities.md)); a managed agent gets at most the default user set |
| any other | refused (`not-known`) |

A web statement also names the app (`appId`) and the capabilities it asks for, inside the signed bytes: the grant holds exactly those (a call cannot add to them), and a renewal names no app, so it adds none. The coasys.id site signs a web statement with the master key it holds, sealed in the browser, or with a linked browser's own device key (["link this browser"](../../../ad4m-identity-core/src/browser_link.rs)). The app's page holds neither. A linked browser's key has no mark in the log, so the executor cannot tell it from an app's key: the site's code gives it web statements only, but whoever makes that key sign a native statement gets what an app's key gets, the operator role included. The executor admits a master key only for a web statement and refuses it for a native one, so a master key never gets the operator role; a rotated-away master key ends its grants at once. Only the site signs for the origin the browser reports for the page.

5. A renewal sends a new challenge in a statement that names the grant, signed with the same key. Open sockets stay open. While the executor cannot read the log, it renews on the cached log for up to 1 hour after the last successful check.
6. A key session ends when its grant expires or is revoked (`user.logout`, `user.endAllSessions`), and when:
   - the key stops being valid: at once when the cache learns the new verdict, else at the re-check every 5 minutes;
   - a re-check cannot read the log, and the last successful check is 1 hour old;
   - the grant's agent no longer speaks for the identity.

   At start, before the API serves, the executor ends the grants whose key the cached log refuses. A cache that cannot judge keeps a grant whose last successful check is under an hour old, and ends one past that.
7. `user.endAllSessions` from a key session ends the key sessions of its identity; that needs no capability. Ending the other grants on the agent (its password logins and approved apps) needs `agent/UPDATE`, from a key session or a session on a managed agent. `user.currentSession` answers the session's role, identity and expiry.
8. An app that a key session approves gets a grant bound to the same key ([App grants](../access/app-grants.md)).
9. `agent.signSessionStatement` (local only) signs a statement with the main agent's device key, as the main agent's identity.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/identity/key_login.rs](../../../rust-executor/src/identity/key_login.rs): `login`, `renew`, `Audiences`, `end_all_sessions`, `run_key_session_watch`, `recheck_key_grants`, `sign_statement`; rules in [AGENTS.md](../../../rust-executor/src/identity/AGENTS.md).
- [rust-executor/src/api/key_login_ws.rs](../../../rust-executor/src/api/key_login_ws.rs): the `user.*` methods of key login.
- [rust-executor/src/identity/types.rs](../../../rust-executor/src/identity/types.rs): `KeyStatement`, `KeySessionResult`, `SessionInfo`.
- [rust-executor/src/identity/resolver.rs](../../../rust-executor/src/identity/resolver.rs): `Resolver::session_key`.
- [rust-executor/src/agent/grants.rs](../../../rust-executor/src/agent/grants.rs): `KeyBinding`, `mint_key_grant`, `Grants::renew`, `revoke_key`.
- [ad4m-identity-core/src/domain.rs](../../../ad4m-identity-core/src/domain.rs): `SESSION_DOMAIN`.
- [core/src/agent/AgentClient.ts](../../../core/src/agent/AgentClient.ts): `sessionChallenge`, `loginWithKey`, `renewSession`, `currentSession`, `endAllSessions`, `signSessionStatement`.

</details>
