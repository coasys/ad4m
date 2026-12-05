import type { Participant } from "../e2e/participant.js";
import { POLL_MS, sleep, within } from "../e2e/time.js";
import { PROBE_MS } from "./timing.js";
import type { WsShaper } from "./wsproxy.js";

/**
 * The client of `shaper` dialled a new connection after `before` (the ids
 * open when the fault hit), and an RPC `participant` made was answered over
 * it, within `boundMs`: the answer must arrive inside the bound, and no probe
 * waits past it. An old connection may still be open (a silent one waits out
 * its close handshake); what counts is that the answer crossed the new one.
 * Returns the new connection's id.
 */
export async function reconnected(shaper: WsShaper, participant: Participant, before: number[], boundMs: number): Promise<number> {
  const deadline = Date.now() + boundMs;
  const newest = Math.max(0, ...before);
  let last = "no new connection";
  while (Date.now() < deadline) {
    const fresh = shaper.connections().filter((c) => c.conn > newest && c.open);
    if (fresh.length) {
      const conn = fresh[fresh.length - 1];
      try {
        await within(Math.min(PROBE_MS, deadline - Date.now()), participant.probe(), "the probe RPC");
        const after = shaper.connections().find((c) => c.conn === conn.conn);
        if (Date.now() > deadline) last = `the probe RPC was answered after the ${boundMs}ms bound`;
        else if (after && after.open && after.downBytes > conn.downBytes && after.upBytes > conn.upBytes) return conn.conn;
        else last = `the probe RPC was not answered over connection ${conn.conn}`;
      } catch (error) {
        last = error instanceof Error ? error.message : String(error);
      }
    }
    await sleep(POLL_MS);
  }
  throw new Error(`${participant.name}'s socket did not come back within ${boundMs}ms: ${last}`);
}
