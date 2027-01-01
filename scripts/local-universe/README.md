# Local universe launcher

`pnpm local <command>` starts every service of the `local` universe on loopback, with temporary
data. An executor started with `--universe local` then needs no service of any other universe.
The default needs no network at all.

It is a Node ESM script (Node 22 or later, built-ins only). It is not an `ad4m` CLI command.

## Commands

| Command | What it does |
|---|---|
| `pnpm local up [flags]` | Starts the services, waits until each is healthy, prints a table. A second `up` refuses while one runs. |
| `pnpm local down` | Stops every service (TERM, then KILL), then checks that each port is free. |
| `pnpm local status [--json]` | Shows each service with its URL, state and log file. Exit code 1 when one is not running. |
| `pnpm local mail [--limit n] [--to address] [--json]` | Shows the newest mails and their 6-digit codes. |
| `pnpm local reset [--yes]` | Deletes the state folder. Asks first. Refuses while the universe runs. |

`up` flags:

| Flag | Meaning |
|---|---|
| `--holochain` | Also start the Holochain bootstrap and relay server: `AD4M_KITSUNE2_BOOTSTRAP_SRV`, else the pinned `kitsune2-bootstrap-srv` in `.hc-toolchain/bin` (`bash scripts/install-hc-toolchain.sh`). Another version on `PATH` is not used: its wire protocol can differ from the executor's kitsune2. |
| `--executor` | Also start one multi-user executor. Its admin credential is in `<state>/secrets.json`. |
| `--executor-port n` | Port of that executor (default: 12000). |
| `--no-captcha` | `CAPTCHA=off`: the identity services ask for no captcha. |
| `--turnstile` | Cloudflare Turnstile test keys. Needs the network and a browser. |
| `--identity-services path` | The identity-services checkout (default `../identity-services`); needed unless the Worker, the site and the captcha page are all skipped. |
| `--no-link-server`, `--no-gateway` | Do not start that service. An executor needs the gateway: with `--no-gateway`, `startExecutor` (and so `--executor` and the e2e's identity and sync phases) fails. |
| `--port name=n` | Move `store`, `mail`, `captcha-page`, `services-worker`, `link-server`, `gateway` or `holochain`. Only the store's new URL reaches a separate executor (through the env file); the other ports are for tests that start no executor. The ports of the identity site and the other services stay as `universes.json` says. |

## Services

The ports of the first block come from `universes.json` (`local`). They are not repeated in the code.

| Service | Address | Started with |
|---|---|---|
| identity store | `127.0.0.1:8080` | `identity-store` binary (built by `cargo build -p identity-store` when missing) |
| identity site and `/api` | `127.0.0.1:8082` | built identity site (`vite build`), served by the launcher; `/api/*` goes to the Worker with the site's `Host`, as on the one origin of Pages (the membrane and the Unyt agent signature name that origin) |
| link server | `127.0.0.1:3456` | `link-server/dist/index.js` (`pnpm --filter @coasys/link-server build`). It syncs the spaces of the seed's server link language. It runs with `--auto-admit`, so every local executor can join a room, and with `--membrane-store-keys` set to the local identity store's key: a room is created, and a stranger joins, only with a pass of that store (the executor adds it for a vouched agent). |
| Holochain bootstrap and relay | `127.0.0.1:4433` | only with `--holochain` |
| bootstrap store gateway | `127.0.0.1:8787` | `wrangler dev --local` on `bootstrap-store-gateway` (its own `wrangler` devDependency, installed when missing; no identity-services checkout), with `STORE_KEYS` set to the local identity store's key: a write needs a pass of that store, which only a vouched identity gets (so an executor with no vouched identity cannot publish a neighbourhood, a language or a file here), or the `REPLACE_TOKEN` of the state folder (`secrets.json`). It builds `@coasys/identity-wasm` first when `pkg/` is missing. Once it answers, `up` puts the seed's languages in it with that token (`publishLocalLanguages`), as the deployed bootstrap publish does with its operator token. The seed's language-language and neighbourhood language keep their data here, so every executor of the universe finds the spaces and languages of the others. Their bundles name `127.0.0.1:8787`, and the seed names that URL: an executor reaches the gateway only on that port (`--port gateway=n` is for tests that start no executor). |
| web app | `127.0.0.1:5173` | not started (the port an app's dev server takes) |

Launcher services (not in `universes.json`):

| Service | Address | What |
|---|---|---|
| mail | `127.0.0.1:8025` | The mail catcher: an HTML list and `GET /messages` (JSON). |
| identity services Worker | a free port | `wrangler dev --local` in the identity-services checkout. Only the site and the captcha page talk to it. |
| captcha page | `127.0.0.1:8083` | A proxy to the Worker that keeps the `Host` header. The self-hosted captcha's widget page works only on that host. |
| Unyt joining service (stand-in) | a free port | Only with `unytJoining` (the e2e's Unyt phase). See [The Unyt join](#the-unyt-join). |

An executor: none starts by default. `up` prints the command to start one:

```sh
source <state>/env && AD4M_ADMIN_CREDENTIAL=<credential> ad4m-executor run --universe local --enable-multi-user true
```

The `local` seed names identity services at `http://127.0.0.1:8082`, so an executor on `--universe local` with custody runs the email check and needs `pnpm local up` first (or a seed without `identityServices`).

## State folder

`~/.ad4m-local-universe/` (override with `AD4M_LOCAL_STATE`). It holds the databases, the logs
(`<state>/logs/<service>.log`), `universe.json` (what runs), `env` (what an executor needs) and
`secrets.json`. The secrets are made on the first `up`, kept at mode 600 and never printed. The
launcher writes no `.dev.vars` into the identity-services checkout: it passes the Worker's
settings with `--env-file <state>/identity-services/worker.vars` (mode 600).

## Sibling checkouts

The identity services are another repository. The launcher looks for it beside this checkout:

```sh
git clone https://github.com/coasys/identity-services ../identity-services
```

Run `pnpm install` in `identity-services` (it needs `wrangler` and `vite`). Override the path with
`--identity-services` or `AD4M_LOCAL_IDENTITY_SERVICES`.
A missing checkout stops `up` with a message that names the `git clone` line. The link server
uses `better-sqlite3`, a native module. It must be built for the Node that runs the launcher. When it is not,
`up` stops and prints the fix: `pnpm rebuild better-sqlite3` in that checkout, or start the launcher with the Node that installed it.

## Captcha

| Mode | Flag | Network |
|---|---|---|
| `local` (default) | none | none. The identity services run `CAPTCHA=local` and a page on `127.0.0.1:8083` with an "I'm a person" button. |
| `turnstile` | `--turnstile` | yes (Cloudflare Turnstile test keys) |
| `off` | `--no-captcha` | none |

The default mode needs an identity-services checkout that has the `local` captcha
(`docs/captcha.md` there). The Worker accepts `CAPTCHA=local`, `CAPTCHA=off` and the Turnstile test
keys only with `ENVIRONMENT=development` and `EMAIL_SENDER=log`, so the launcher sets both.
The custody service decides how the email check runs, and the launcher's test follows the screens it shows:

- `check-email-in-browser`: custody opens `<identity site>/email?did=…&state=…&return=…` with the system opener and takes the token back on a loopback port. The page sends the captcha token. The test puts an `xdg-open` of its own first on `PATH`, then does what the page does (a captcha token, `email/start`, the code from the mail catcher, `email/verify`) and sends the token to `return`. This works with every captcha mode.
- `enter-email`, `enter-email-code`: custody asks for the email in its own window. That step sends no captcha token, so it needs `--no-captcha` (e2e: `--captcha off`); with another mode the test stops and says so.

## Mail

The Worker's log sender writes each mail to its log as one JSON line. The mail catcher follows
the Worker's log and keeps each mail under `<state>/mail/messages`.
`pnpm local mail` shows the codes; so does `http://127.0.0.1:8025`.

## End to end test

`pnpm local:e2e [--captcha off|local|off,local] [--api-only] [--identity-services path] [--no-link-server] [--no-gateway] [--no-unyt] [--port name=n]`
starts its own universe in a fresh temporary state folder (`ad4m-local-universe-e2e-*` in the system temp folder, one per run and mode, deleted after it), so a second run or a running `pnpm local up` is untouched. Every service and the executor start on a free port of their own (`--port name=n` fixes one), so runs in parallel, and other programs on the machine, do not collide, except the gateway, which keeps its port of `universes.json` (the seed's languages name it): two runs, or a run and `pnpm local up`, cannot hold it together; `pnpm local up` keeps the ports of `universes.json`. It then stops the universe and checks the ports.

- `off` (default): an executor and the real `ad4m-custody` make an identity with the email check. The test reads the key log from the store and requires `vouched: true`.
- `local`: checks the self-hosted captcha at the Worker: a request with no token, and with a token for another DID, is refused; a token works once. Then it makes the identity as in `off`, unless `--api-only`. Only a custody with the browser email page passes the captcha; the other stops with a message.

Use `--captcha off,local` to run both, each in its own universe. `--api-only` leaves out the identity phase of `local` (the sync phase still makes the identities of its two executors). `--port name=n` moves a port, as in `up`.

After the identity phase, each universe runs the sync phase, unless `--no-link-server` is set:

1. It starts two executors (`executorWithIdentity` of `stack.mjs`: `startExecutor` with a `name`, on free ports) and gives each a vouched identity through its own custody and the email check (as in `off`, also with `--api-only`): the link server and the gateway take a room's creator, a joiner and a write only with a pass of the universe's identity store, which only a vouched identity gets. They share no store of neighbourhoods or languages: each finds what the other made only in the universe's gateway.
2. Executor A applies the server link language template of the seed. It passes the link server's URL as `SERVER_URL`, as an app does. A creates a perspective, publishes it as a neighbourhood and adds a link. The test requires the neighbourhood, and the meta and bundle of the language A made, in the gateway.
3. Executor B joins the neighbourhood URL, waits for `LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED` or `SYNCED`, and reads A's link. B adds a link, and A reads it.
4. The test opens `<state>/link-server/data.sqlite` read-only. It requires one room with A as admin, both DIDs as members, and the links of both as commits.

The first universe then runs the Unyt phase, unless `--no-unyt` is set ([The Unyt join](#the-unyt-join)):

1. An executor with no membrane identity calls `runtime.unytJoin`. It must be refused with code 403 ("must join a Coasys ID first").
2. An executor with a vouched identity (`executorWithIdentity`, with the Holochain conductor) calls it with another email. It must be refused with `data.code` `email-not-vouched`. The Worker's log must then hold exactly one `/api/unyt/join` request, this one (403, with the refusal's correlation id), so the first executor sent none; the stand-in must have taken no join.
3. It calls `runtime.unytJoin` with its vouched email. The stand-in must log one join of its agent key, partner `coasys-local` and its DID as reference, and the signature of its provision; the Worker must log the join as 200. Then `runtime.unytStatus` must reach `joined` with the DNA hash the stand-in signed for, no install error and a ledger, and `runtime.unytInitializeNetwork` (a zome call on the new cell) must answer the unit `HF`.

The identity and the sync phase need `AD4M_EXECUTOR` and `AD4M_CUSTODY` (or `AD4M_TARGET_DIR`, or builds under `target/`); the Unyt phase also needs the `ad4m` CLI and `kitsune2-bootstrap-srv` (`AD4M_KITSUNE2_BOOTSTRAP_SRV`, or `.hc-toolchain/bin`).
`pnpm local:test` runs the unit tests (no network, no sibling checkout).

CI runs `--captcha off,local --api-only` (with the sync phase, the Unyt phase and the gateway) in `integration-tests-local-universe` and the unit tests in `deploy-scripts`. The job installs `better-sqlite3` for the link server with `pnpm --filter @coasys/link-server install`.
The job checks out the public `coasys/identity-services` at the commit in `.circleci/identity-services.ref` (a commit that has the Worker's `/api/unyt/join`; write a newer `dev` commit there when it passes the job and `browser-live`, whose world starts this universe with `startUniverse` and its executors with `executorWithIdentity`) into `.ci/identity-services` of its own working folder, passes it with `--identity-services`.

## The Unyt join

With `unytJoining` (`startUniverse`; the e2e's Unyt phase) the universe runs its Holochain bootstrap and relay and `scripts/local-universe/unyt-joining.mjs`, a stand-in for Unyt's joining service. Everything else on the path is the real program: the executor's `runtime.unytJoin` (its agent signature and membrane headers), the identity services' Worker (`/api/unyt/join`: membrane, agent signature, vouch, then the joining service), the provision check and the cell install in the executor, and the alliance DNA on the universe's kitsune2.

The joining service is the one part that is not real: Unyt's is a hosted service that takes only its own partners' API keys and signs with Unyt's joining-server key, which no local run may hold. The stand-in answers the contract the Worker calls (`src/unyt/joining.ts` of identity-services): `POST /v1/join` with `X-Partner-Api-Key` and the delegated verification (partner, claims equal to the attested claims, `verified_at` within 24 hours), then `GET /v1/join/{session}/provision`. Its refusal codes other than `claims_mismatch` and `agent_already_joined` are its own. It signs each membrane proof with `ad4m unyt testnet-provision` and a test signer made in the state folder (`ad4m unyt testnet-signer`). The first agent key that joins is the network's progenitor. The provision names the universe's bootstrap and relay. The executors trust that signer as they trust a real one: the universe seed's `unytTrustedSigners` (and `AD4M_UNYT_TRUSTED_SIGNERS` in `<state>/env`). The Worker gets `JOINING_SERVICE_URL`, `JOINING_SERVICE_PARTNER_ID` (`coasys-local`) and a `JOINING_SERVICE_API_KEY` made for the state folder (`secrets.json`) in its vars file. `unyt-joining.test.mjs` holds the stand-in's contract tests.

## Use as a module

`stack.mjs` exports what the commands use. Each `start*` returns `{name, url, port, stop, ...}`. `startExecutor` takes a `name` (default `executor`) to start more than one executor; they share the `executor` folder's agent profiles (the agent language's `storagePath`); neighbourhoods and languages are in the gateway.

```js
import { startUniverse, Custody, findProgram, codeFor } from './scripts/local-universe/stack.mjs';

const universe = await startUniverse({ stateDir, captcha: 'off', skip: ['link-server'] });
// universe.services.store.url, universe.services.mail.url, ...
await universe.stop();
```

`ports` moves any service's port by its name, as `--port` does, and also `web-app`: the app address that the identity site lists (a test that serves the web app on a free port passes it). `freePorts()` gives a free port to every service but the gateway, and one for an executor (`{ports, executorPort}`, options of `startUniverse`).

`executorWithIdentity(universe, { name, port })` starts a single-user executor with its own `ad4m-custody` and makes a vouched identity through the email check, with the universe's captcha. It returns `{executor, custody, did, email, screens, vouched}`; `holochain: true` starts it with the Holochain conductor; `universe.stop()` stops the executor, the caller stops `custody`. The e2e's identity and sync phases and `scripts/browser-live-world.mjs` use it.

## `status --json`

```json
{
  "running": true,
  "healthy": true,
  "startedAt": "2026-01-01T00:00:00.000Z",
  "stateDir": "<state folder>",
  "captcha": "local",
  "services": [
    { "name": "store", "url": "http://127.0.0.1:8080", "port": 8080, "pid": 1, "pgid": 1, "log": "<state>/logs/store.log", "health": { "url": "http://127.0.0.1:8080/v1/pow" }, "state": "running" }
  ]
}
```

`state` is `running`, `unhealthy` (the process lives, its health URL does not answer) or `crashed` (the process is gone).
