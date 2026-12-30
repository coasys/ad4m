// The command line of `pnpm local`: a command, flags and `--port name=number` overrides.

/** The commands, each with the flags it takes. */
export const COMMANDS = {
  up: ['holochain', 'executor', 'no-captcha', 'turnstile', 'no-hosting-index', 'no-link-server', 'no-gateway', 'identity-services', 'hosting-index', 'port', 'executor-port'],
  down: [],
  status: ['json'],
  mail: ['limit', 'to', 'json'],
  reset: ['yes'],
  help: [],
};

/** Flags that take a value. `port` may repeat. */
const VALUE_FLAGS = new Set(['identity-services', 'hosting-index', 'port', 'executor-port', 'limit', 'to']);

/** The ports a person may move with `--port name=number`. Only the store is named in the executor's env file; the others serve no executor. */
export const MOVABLE_PORTS = ['store', 'mail', 'captcha-page', 'services-worker', 'link-server', 'gateway', 'hosting-index', 'holochain'];

export class UsageError extends Error {}

/**
 * Parses `argv` (without `node` and the script). Returns `{command, flags, ports}`:
 * `flags` has `true` for a switch and a string for a value; `ports` maps a name to a number.
 * Throws `UsageError` for an unknown command or flag, a missing value or a bad port.
 */
export function parseArgs(argv) {
  const [command = 'help', ...rest] = argv;
  const name = command === '--help' || command === '-h' ? 'help' : command;
  if (!(name in COMMANDS)) throw new UsageError(`Unknown command "${command}". Commands: ${Object.keys(COMMANDS).join(', ')}.`);
  const allowed = new Set(COMMANDS[name]);
  const flags = {};
  const ports = {};
  for (let i = 0; i < rest.length; i++) {
    const arg = rest[i];
    if (!arg.startsWith('--')) throw new UsageError(`Unexpected argument "${arg}" for "${name}".`);
    let flag = arg.slice(2);
    let value;
    const eq = flag.indexOf('=');
    if (eq >= 0) {
      value = flag.slice(eq + 1);
      flag = flag.slice(0, eq);
    }
    if (!allowed.has(flag)) throw new UsageError(`"${name}" has no flag --${flag}.`);
    if (VALUE_FLAGS.has(flag)) {
      if (value === undefined) value = rest[++i];
      if (value === undefined || value === '' || value.startsWith('--')) throw new UsageError(`--${flag} needs a value.`);
      if (flag === 'port') {
        Object.assign(ports, parsePortMove(value));
      } else if (flag === 'executor-port') {
        flags[flag] = parsePort(value, '--executor-port');
      } else if (flag === 'limit') {
        const limit = Number(value);
        if (!Number.isInteger(limit) || limit < 1) throw new UsageError('--limit needs a whole number above 0.');
        flags[flag] = limit;
      } else {
        flags[flag] = value;
      }
    } else {
      if (value !== undefined) throw new UsageError(`--${flag} takes no value.`);
      flags[flag] = true;
    }
  }
  if (flags['no-captcha'] && flags.turnstile) throw new UsageError('Use only one of --no-captcha and --turnstile.');
  return { command: name, flags, ports };
}

/** The services that `--no-hosting-index`, `--no-link-server` and `--no-gateway` leave out, as `startUniverse`'s `skip`. */
export const skippedServices = (flags) => ['hosting-index', 'link-server', 'gateway'].filter((name) => flags[`no-${name}`]);

/** `name=number` of `--port` as `{name: number}`; a `UsageError` for a name that is not movable or a bad port. */
export function parsePortMove(text) {
  const [name, number] = String(text).split('=');
  if (!MOVABLE_PORTS.includes(name)) throw new UsageError(`--port moves only ${MOVABLE_PORTS.join(', ')}; "${name}" is fixed by universes.json.`);
  return { [name]: parsePort(number, `--port ${name}`) };
}

/** A TCP port from text, or a `UsageError`. */
export function parsePort(text, what = 'port') {
  const port = Number(text);
  if (!/^\d+$/.test(String(text ?? '')) || port < 1 || port > 65535) throw new UsageError(`${what} needs a port from 1 to 65535, got "${text}".`);
  return port;
}

export const USAGE = `Usage: pnpm local <command> [flags]

Commands:
  up       Start the local universe: every service on loopback, data in the state folder.
  down     Stop every service and check that the ports are free.
  status   Show each service: URL, state and log. --json prints it as JSON.
  mail     Show the newest mails of the local mailbox and their 6-digit codes.
  reset    Delete the state folder (asks first; --yes skips the question).

up flags:
  --holochain                   Also start the Holochain bootstrap and relay server (:4433).
  --executor                    Also start one multi-user executor (admin credential in the state folder).
  --executor-port <n>           Port of that executor (default 12000).
  (default captcha)             A self-hosted captcha (CAPTCHA=local). It needs no network at all.
  --turnstile                   Cloudflare Turnstile with its test keys. Needs internet for the widget.
  --no-captcha                  CAPTCHA=off: no widget (the email page cannot be used in a browser).
  --no-hosting-index            Do not start the hosting index (its repository is private).
  --no-link-server              Do not start the link server.
  --no-gateway                  Do not start the bootstrap store gateway.
  --identity-services <path>    Checkout of coasys/identity-services (default ../identity-services).
  --hosting-index <path>        Checkout of coasys/adam-executor-index (default ../adam-executor-index).
  --port <name>=<n>             Move ${MOVABLE_PORTS.join(', ')}. Only "store" reaches the executor (env file).

mail flags:
  --limit <n>   Messages to show (default 5).   --to <address>   Only mail to this address.   --json   Print JSON.

Environment: AD4M_LOCAL_STATE (state folder), AD4M_LOCAL_IDENTITY_SERVICES, AD4M_LOCAL_HOSTING_INDEX.
`;
