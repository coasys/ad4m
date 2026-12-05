/**
 * Publish retry on reconnect.
 *
 * Shared logic used by both the Chrome offscreen document and the Firefox
 * base-executor to retry failed publishes when the WebSocket reconnects.
 * Pings the linker for peer count, resets exhausted-retry ops back to
 * pending, then processes the queue.
 */

import { decodeHashFromBase64 } from "@holochain/client";
import type { WebSocketNetworkService } from "../network/websocket-service.ts";
import type { PublishService } from "./publish-service.ts";
import type { PublishTracker } from "./publish-tracker.ts";
import type { Logger } from "./../../../shared/src/index.ts";

/**
 * Ping the linker for peer availability, reset failed ops, then process
 * the publish queue for all registered DNAs.
 *
 * On reconnect the previous failure reasons (e.g. "no peers") are likely
 * stale, so all failed ops — including those that exhausted their retry
 * limit — are reset to Pending before queue processing.
 *
 * @param wsService - WebSocket service (for peer count and registrations)
 * @param publishService - Publish service (for queue processing)
 * @param tracker - Publish tracker (for resetting failed ops)
 * @param log - Logger instance
 * @param timeoutMs - Max time to wait for pong (default 5000)
 */
export async function retryPublishesAfterReconnect(
  wsService: WebSocketNetworkService,
  publishService: PublishService,
  tracker: PublishTracker,
  log: Logger,
  timeoutMs = 5000,
): Promise<void> {
  const peerCount = await wsService.pingForPeerCount(timeoutMs);

  const registrations = wsService.getRegistrations();
  if (registrations.length === 0) {
    log.info(`Reconnected (peer count: ${peerCount ?? 'unknown'}), no DNAs registered — skipping publish retry`);
    return;
  }

  const uniqueDnas = new Set(registrations.map(r => r.dna_hash));
  const dnaEntries = [...uniqueDnas].map(b64 => ({ b64, hash: decodeHashFromBase64(b64) }));

  // Reset all failed ops back to Pending so they get retried,
  // including ops that exhausted their retry count.
  const resetCount = await tracker.resetFailedForDnas(dnaEntries.map(e => e.hash));

  log.info(`Reconnected (peer count: ${peerCount ?? 'unknown'}) — retrying publishes for ${dnaEntries.length} DNAs${resetCount > 0 ? `, reset ${resetCount} failed ops` : ''}`);

  for (const { b64, hash } of dnaEntries) {
    publishService.processQueue(hash).catch(err => {
      log.warn(`Auto-retry failed for DNA ${b64.substring(0, 15)}...:`, err);
    });
  }
}
