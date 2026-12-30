// What the launcher reads from universes.json (`local`): the fixed address of each service.
// The ports live there only; nothing here repeats them.
import { readFileSync } from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

/** The root of this ad4m checkout. */
export const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..');

/** universes.json key of each service that the local universe names, by the launcher's name. */
const KEYS = {
  store: (u) => u.identityStore?.url,
  'identity-services': (u) => u.identityServices,
  'hosting-index': (u) => u.hostingIndex,
  'link-server': (u) => u.linkServer,
  gateway: (u) => u.bootstrapStoreGateway,
  holochain: (u) => u.holochainBootstrap,
  'web-app': (u) => u.webApp,
};

/** The port of a loopback `http://127.0.0.1:<port>` URL; throws for anything else. */
export function loopbackPort(url, what = 'URL') {
  let parsed;
  try {
    parsed = new URL(url);
  } catch {
    throw new Error(`universes.json: ${what} "${url}" is not a URL.`);
  }
  // `new URL` drops the default port of the scheme, so `http://127.0.0.1:80` has an empty `port`; a URL with no port at all must still fail.
  // Only the literal authority `127.0.0.1:80` counts: a path such as `\app:80` is no port.
  const port = parsed.port || (/^http:\/\/127\.0\.0\.1:80(?=[/?#]|$)/i.test(url.trim()) ? '80' : '');
  if (parsed.protocol !== 'http:' || parsed.hostname !== '127.0.0.1' || !port) {
    throw new Error(`universes.json: ${what} "${url}" must be http://127.0.0.1:<port> in the local universe.`);
  }
  return Number(port);
}

/**
 * The local universe's services: `{name: {url, port}}` for `store`, `identity-services`, `hosting-index`,
 * `link-server`, `gateway`, `holochain` and `web-app`. `file` is the path of universes.json.
 * Throws when the `local` universe or one of these services is missing.
 */
export function readLocalUniverse(file = path.join(ROOT, 'universes.json')) {
  const local = JSON.parse(readFileSync(file, 'utf8')).universes?.local;
  if (!local) throw new Error(`${file} has no "local" universe.`);
  const services = {};
  for (const [name, pick] of Object.entries(KEYS)) {
    const url = pick(local);
    if (!url) throw new Error(`universes.json: the local universe names no ${name}.`);
    services[name] = { url: url.replace(/\/$/, ''), port: loopbackPort(url, name) };
  }
  return services;
}
