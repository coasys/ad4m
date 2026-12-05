/**
 * Lair Client Provider
 *
 * Provides access to the Lair client for signing operations.
 * The client must be configured by the extension before WASM execution.
 */

import {
  type AgentPubKey,
  type ActionHash,
  type Action,
  type Signature,
  ActionType,
  sliceCore32,
} from "@holochain/client";
import type { ILairClient, Ed25519Signature } from "./../../../lair/src/index.ts";
import type { MigrationTarget } from "../types/holochain-types.ts";

/**
 * Global Lair client instance
 */
let lairClient: ILairClient | null = null;

/**
 * Set the Lair client to use for signing
 */
export function setLairClient(client: ILairClient): void {
  lairClient = client;
}

/**
 * Get the current Lair client
 * @throws Error if no client has been set
 */
export function getLairClient(): ILairClient {
  if (!lairClient) {
    throw new Error(
      "[LairClient] No Lair client set. Call setLairClient() first."
    );
  }
  return lairClient;
}

/**
 * Check if a Lair client has been set
 */
export function hasLairClient(): boolean {
  return lairClient !== null;
}

/**
 * Clear the Lair client (for testing)
 */
export function clearLairClient(): void {
  lairClient = null;
}

/**
 * Sign serialized action bytes using the agent's key
 *
 * IMPORTANT: Holochain signs the msgpack-serialized Action struct,
 * NOT the ActionHash. Use serializeAction() from the types/holochain-serialization
 * module to get the correct bytes.
 *
 * Uses the Lair client's synchronous signing (key must be preloaded).
 *
 * @param agentPubKey - 39-byte AgentPubKey (with prefix and location)
 * @param serializedAction - Msgpack-serialized Action bytes
 * @returns 64-byte Ed25519 signature
 */
export function signAction(
  agentPubKey: AgentPubKey,
  serializedAction: Uint8Array
): Signature {
  const client = getLairClient();

  // Extract raw 32-byte Ed25519 key from 39-byte AgentPubKey
  const rawPubKey = sliceCore32(agentPubKey);

  // Sign the serialized action bytes (NOT the hash)
  return client.signSync(rawPubKey, serializedAction) as Signature;
}

/**
 * Determine which agent's key signs (and verifies) a given action.
 *
 * Ported from `action_signer` in
 * `holochain/crates/holochain_keystore/src/action_ext.rs`: every action is
 * signed by `header.author`, with one exception - a `CloseChain` that names
 * an *agent* migration target is signed by that destination agent instead,
 * so the forward reference it carries is provably endorsed by the agent it
 * points to. The `{ Agent: ... }` tag on `new_target` (rather than
 * `@holochain/client`'s untagged `DnaHash | AgentPubKey` type) is explained
 * on `MigrationTarget` in `../types/holochain-types`.
 */
export function actionSigner(action: Action): AgentPubKey {
  if (action.data.type === ActionType.CloseChain) {
    const newTarget = (action.data as { new_target?: MigrationTarget }).new_target;
    if (newTarget && "Agent" in newTarget) {
      return newTarget.Agent;
    }
  }
  return action.header.author;
}
