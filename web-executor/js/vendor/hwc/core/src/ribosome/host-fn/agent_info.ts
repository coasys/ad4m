/**
 * agent_info host function
 *
 * Returns information about the current agent.
 */

import type { HostFunctionImpl } from "./base.ts";
import { deserializeFromWasm, serializeResult } from "../serialization.ts";
import { getStorageProvider } from "../../storage/storage-provider.ts";
import { hashFrom32AndType, HoloHashType } from "@holochain/client";

/**
 * Agent info response structure
 *
 * Matches holochain_zome_types::info::AgentInfo
 */
export interface AgentInfo {
  /** Agent's initial public key (Ed25519) */
  agent_initial_pubkey: Uint8Array;

  /**
   * Chain head information as tuple: (ActionHash, u32, Timestamp)
   * [0]: Action hash (39 bytes - HoloHash format)
   * [1]: Sequence number (u32)
   * [2]: Timestamp - newtype serializes as bare i64
   */
  chain_head: [Uint8Array, number, number];
}

/**
 * agent_info host function implementation
 *
 * Returns agent's public key and real chain head information.
 */
export const agentInfo: HostFunctionImpl = (context, inputPtr, inputLen) => {
  const { callContext, instance } = context;
  const storage = getStorageProvider();

  // Get agent pub key from cell ID (may be 32 or 39 bytes)
  const [dnaHash, cellAgentPubKey] = callContext.cellId;

  // Construct proper AgentPubKey (39 bytes) using @holochain/client utility
  // If already 39 bytes with prefix, use as-is; otherwise wrap the 32-byte key
  const agentPubKey = cellAgentPubKey.length === 39
    ? cellAgentPubKey
    : hashFrom32AndType(cellAgentPubKey.slice(0, 32), HoloHashType.Agent);

  // Get real chain head from storage (always synchronous)
  const storedChainHead = storage.getChainHead(dnaHash, cellAgentPubKey);

  let actionHash: Uint8Array;
  let actionSeq: number;
  let timestamp: number;

  if (storedChainHead) {
    // Return real chain head
    actionHash = storedChainHead.actionHash;
    actionSeq = storedChainHead.actionSeq;
    timestamp = Number(storedChainHead.timestamp);
  } else {
    // No chain head yet (genesis state) - create zero-filled action hash
    actionHash = hashFrom32AndType(new Uint8Array(32), HoloHashType.Action);
    actionSeq = 0;
    timestamp = Date.now() * 1000;
  }

  // Chain head data as tuple: (ActionHash, u32, Timestamp)
  // Note: Timestamp(i64) is a newtype that serializes as just the i64, not wrapped
  const chainHead: [Uint8Array, number, number] = [
    actionHash, // ActionHash: 39-byte format
    actionSeq, // u32: current sequence
    timestamp, // Timestamp(i64): serializes as bare i64
  ];

  // AgentInfo is a struct: { agent_initial_pubkey, chain_head }
  const agentInfoObject = {
    agent_initial_pubkey: agentPubKey,
    chain_head: chainHead,
  };

  return serializeResult(instance, agentInfoObject);
};
