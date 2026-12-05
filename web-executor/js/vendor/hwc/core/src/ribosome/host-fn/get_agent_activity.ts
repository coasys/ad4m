/**
 * get_agent_activity host function
 *
 * Returns agent activity (chain status and action hashes) for an agent.
 * If the agent is self, reads from local source chain storage.
 * Otherwise queries the network via linker since HWC is a zero-arc node.
 *
 * Input: GetAgentActivityInput { agent_pubkey, chain_query_filter, activity_request, get_options }
 * Output: AgentActivityStatus { valid_activity, rejected_activity, status, highest_observed, warrants }
 *   (0.7 rename of the 0.6 `AgentActivity` response struct — same fields, see
 *   holochain_zome_types::query::AgentActivityStatus)
 *
 * For HWC (zero-arc), queries the network via linker for other agents' data.
 *
 * `get_options` (holochain_zome_types::entry::GetOptions — strategy,
 * remote_agent_count, timeout_ms, as_race) is accepted per the 0.7 4-field
 * input but not acted on: the self/other split below already decides
 * local-vs-network unconditionally (self is always local source-chain data;
 * any other agent always requires the network since HWC holds no DHT shard),
 * so none of GetOptions' network-tuning knobs change behavior for a zero-arc
 * node. This mirrors how `get` only honors `strategy` in compatibility mode.
 */

import type { HostFunctionImpl } from "./base.ts";
import { deserializeTypedFromWasm, serializeResult } from "../serialization.ts";
import { getNetworkService } from "../../network/index.ts";
import { getStorageProvider } from "../../storage/storage-provider.ts";
import { validateWasmGetAgentActivityInput } from "../wasm-io-types.ts";
import { HostFnError } from "../error.ts";
import { bytesEqual } from "./bytes-equal.ts";
import type { ChainItems } from "../../network/types.ts";
import type { ActionHash } from "../../types/holochain-types.ts";

export const getAgentActivity: HostFunctionImpl = (context, inputPtr, inputLen) => {
  const { callContext, instance } = context;
  const [dnaHash, selfAgent] = callContext.cellId;

  // Deserialize input
  const input = deserializeTypedFromWasm(
    instance,
    inputPtr,
    inputLen,
    validateWasmGetAgentActivityInput,
    "GetAgentActivityInput"
  );

  const agentPubKey = input.agent_pubkey;
  const activityRequest: 'status' | 'full' =
    input.activity_request === 'Status' ? 'status' : 'full';

  // Self short-circuit: own chain activity is in local storage
  if (bytesEqual(agentPubKey, selfAgent)) {
    return getAgentActivityFromLocal(instance, dnaHash, selfAgent);
  }

  // Query network via linker for other agents (zero-arc node pattern)
  const networkService = getNetworkService();
  if (!networkService) {
    throw new HostFnError("Network service not available for get_agent_activity");
  }

  const response = networkService.getAgentActivitySync(
    dnaHash,
    agentPubKey,
    activityRequest,
  );

  if (!response) {
    throw new HostFnError("Network request for agent activity failed");
  }

  // Convert AgentActivityResponse (wire format with ChainItems) to
  // AgentActivity (zome format with Vec<(u32, ActionHash)>)
  const validActivity = chainItemsToHashes(response.valid_activity);
  const rejectedActivity = chainItemsToHashes(response.rejected_activity);

  return serializeResult(instance, {
    valid_activity: validActivity,
    rejected_activity: rejectedActivity,
    status: response.status,
    highest_observed: response.highest_observed,
    warrants: response.warrants || [],
  });
};

/**
 * Build AgentActivity response from local source chain storage.
 */
function getAgentActivityFromLocal(
  instance: WebAssembly.Instance,
  dnaHash: Uint8Array,
  agentPubKey: Uint8Array,
): bigint {
  const storage = getStorageProvider();
  const actions = storage.queryActions(dnaHash, agentPubKey, {});

  if (!actions || actions.length === 0) {
    return serializeResult(instance, {
      valid_activity: [],
      rejected_activity: [],
      status: "Empty",
      highest_observed: null,
      warrants: [],
    });
  }

  // Build valid_activity as [seq, actionHash] pairs, sorted by seq
  const validActivity: Array<[number, ActionHash]> = actions
    .map((a) => [a.actionSeq, a.actionHash] as [number, ActionHash])
    .sort((a, b) => a[0] - b[0]);

  const highest = validActivity[validActivity.length - 1];

  // ChainStatus::Valid wraps ChainHead { action_seq, hash }
  const status = highest
    ? { Valid: { action_seq: highest[0], hash: highest[1] } }
    : "Empty";

  // HighestObserved { action_seq, hash: Vec<ActionHash> } — hash is an array
  const highestObserved = highest
    ? { action_seq: highest[0], hash: [highest[1]] }
    : null;

  return serializeResult(instance, {
    valid_activity: validActivity,
    rejected_activity: [],
    status,
    highest_observed: highestObserved,
    warrants: [],
  });
}

/**
 * Convert ChainItems (wire format) to array of [seq, hash] pairs (zome format).
 */
function chainItemsToHashes(items: ChainItems): Array<[number, ActionHash]> {
  if (items === 'NotRequested') return [];
  if (typeof items === 'object' && 'Hashes' in items) return items.Hashes;
  if (typeof items === 'object' && 'Full' in items) {
    // Full records - extract seq and hash from each record's signed action
    return items.Full.map((record: any) => {
      const action = record?.signed_action?.hashed?.content;
      const hash = record?.signed_action?.hashed?.hash;
      const seq = action?.action_seq ?? 0;
      return [seq, hash] as [number, ActionHash];
    }).filter((pair: [number, ActionHash]) => pair[1] != null);
  }
  return [];
}
