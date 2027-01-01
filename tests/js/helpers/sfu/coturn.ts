/**
 * A real TURN relay for a test: coturn in Docker, set up for the TURN REST API
 * (`use-auth-secret`) as an operator's relay is for `sfu_ice_servers` entries
 * with a `secret`.
 *
 * Callers reach it on TCP only (`--no-udp`), as a caller whose UDP is blocked
 * does. No TLS here: libwebrtc accepts only a certificate that chains to a root
 * it ships, which a test cannot make.
 *
 * It shares the host's network and listens on the machine's LAN address, so it
 * can reach the SFU there (coturn refuses loopback peers).
 */

import { execFileSync } from "node:child_process";
import { existsSync, readFileSync } from "node:fs";
import path from "node:path";
import { createSocket } from "node:dgram";
import { connect } from "node:net";
import { pollUntil } from "../../utils/utils.js";
import { REPO_ROOT } from "../identity.js";
import { deregisterPorts, getFreePorts, registerPorts } from "../ports.js";

const IMAGE = "coturn/coturn:4.19.2";
const REALM = "ad4m.test";

export interface Coturn {
  /** The relay's TURN URL, over TCP. */
  url: string;
  /** What the relay has logged so far: sessions, allocations and refusals. */
  log(): string;
  stop(): void;
}

/** The address of the default route's interface, which the SFU also offers. Sends nothing. */
function lanAddress(): Promise<string> {
  return new Promise((resolve, reject) => {
    const socket = createSocket("udp4");
    socket.once("error", reject);
    // 192.0.2.1 is a documentation address: connecting a UDP socket only picks the route.
    socket.connect(9, "192.0.2.1", () => {
      const { address } = socket.address();
      socket.close();
      resolve(address);
    });
  });
}

const docker = (...args: string[]) => execFileSync("docker", args, { encoding: "utf8", maxBuffer: 64 * 1024 * 1024 });

const accepts = (host: string, port: number) =>
  new Promise<boolean>((resolve) => {
    const socket = connect(port, host);
    socket.once("connect", () => { socket.destroy(); resolve(true); });
    socket.once("error", () => resolve(false));
  });

type TurnCredential = (secret: string, member: string, expiry: number) => { username: string; credential: string };
let identityWasm: Promise<TurnCredential> | undefined;
let turnCredential: TurnCredential | undefined;

/**
 * Load `@coasys/identity-wasm` once, for {@link mintLogin}. Builds the package when `pkg/` is
 * missing, as `stack.mjs` does. Call it before you compute the expiry of a login: a build takes
 * longer than a short login lives.
 */
export function loadIdentityWasm(): Promise<void> {
  identityWasm ??= (async () => {
    const pkg = path.join(REPO_ROOT, "identity-wasm", "pkg");
    const wasm = path.join(pkg, "identity_bg.wasm");
    if (!existsSync(wasm)) {
      execFileSync("pnpm", ["--filter", "@coasys/identity-wasm", "build"], { cwd: REPO_ROOT, stdio: "inherit" });
    }
    const identity = await import(path.join(pkg, "identity.js"));
    identity.initSync({ module: readFileSync(wasm) });
    return identity.turnCredential as TurnCredential;
  })();
  return identityWasm.then((mint) => { turnCredential = mint; });
}

/**
 * The login of the TURN REST API for `member`, ending at unix second `expiry`, minted by
 * `turnCredential` of `@coasys/identity-wasm` (`ad4m_identity_core::turn::turn_credential`), the
 * code the relay-login Worker mints with. A test that needs a login with a short life mints it here,
 * after {@link loadIdentityWasm}; it fails without it.
 */
export function mintLogin(secret: string, member: string, expiry: number): { username: string; credential: string } {
  if (!turnCredential) throw new Error("mintLogin: call loadIdentityWasm first");
  return turnCredential(secret, member, expiry);
}

/** Start coturn with `secret` as its `static-auth-secret`. Fails when Docker cannot run it. */
export async function startCoturn(secret: string): Promise<Coturn> {
  const address = await lanAddress();
  const ports = await getFreePorts(1);
  registerPorts(ports);
  const [port] = ports;
  const name = `ad4m-test-coturn-${process.pid}-${port}`;
  const stop = () => {
    docker("rm", "-f", name);
    deregisterPorts(ports);
  };

  docker(
    "run", "-d", "--name", name, "--network", "host", IMAGE,
    "-n", "--log-file=stdout", "--verbose",
    `--listening-ip=${address}`, `--relay-ip=${address}`, `--listening-port=${port}`,
    "--no-udp", "--no-tls",
    "--use-auth-secret", `--static-auth-secret=${secret}`, `--realm=${REALM}`,
  );
  const log = () => docker("logs", name);
  try {
    await pollUntil(() => accepts(address, port), { timeoutMs: 30_000, intervalMs: 100, label: "coturn to listen" });
  } catch (error) {
    console.error(log());
    stop();
    throw error;
  }
  return { url: `turn:${address}:${port}?transport=tcp`, log, stop };
}
