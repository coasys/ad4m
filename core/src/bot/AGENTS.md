# bot/ — the SDK's `bot.*` calls

`BotClient` (`Ad4mClient.bot`): `createAgent`, `setGrant`, `pause`, `resume`, `revoke`,
`grant`, `list`, `log`. The executor side is `rust-executor/src/bots/`.

- The types (`BotAgent`, `CreatedBot`, `BotActivity`, `BotAction`, `GrantState`, ...) are
  generated from the executor into `src/generated/api/`; do not write them by hand.
- `pause`, `resume` and `revoke` read the grant and write it back with the version read, so a
  grant changed in between answers 409 instead of being overwritten.
- Who may call what is the executor's rule (`rust-executor/src/bots/AGENTS.md`): an app's
  token cannot widen or revoke a grant, so its `resume` and `revoke` answer 403
  `login-required`.
- A bot's harness gives the reason for its writes as the frame's `meta.reason`:
  `ApiClient.setReason` / `Ad4mClient.setReason` for every call, `CallOptions.reason` for one.
- A bot reads an expression through a space of its grant:
  `PerspectiveProxy.getLinkedExpression(url)` (`PerspectiveClient.getLinkedExpression(uuid,
  url)`). `Ad4mClient.expression.get`, `getMany`, `getRaw` and `interactions` answer a bot
  403 `bot-grant`, so `PerspectiveProxy.getExpression` does too.
- Tests: `src/Ad4mClient.test.ts` (`describe('BotClient')`); end to end in
  `tests/js/tests/identity.test.ts`.
