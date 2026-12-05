/**
 * delete host function (actually "delete_entry" in Holochain)
 *
 * Marks an entry as deleted on the source chain.
 */

import type { HostFunctionImpl } from "./base.ts";
import { deserializeTypedFromWasm, serializeResult } from "../serialization.ts";
import { getStorageProvider } from "../../storage/storage-provider.ts";
import { isEntryAction } from "../../storage/types.ts";
import type { DeleteAction, ChainHead } from "../../storage/types.ts";
import { validateWasmDeleteInput } from "../wasm-io-types.ts";
import { computeActionHashV2, serializeAction } from "../../hash/index.ts";
import { buildDeleteAction } from "../../types/holochain-serialization.ts";
import { signAction } from "../../signing/index.ts";
import { checkPrevTimestamp } from "../sys-validate.ts";

/**
 * delete host function implementation
 *
 * Creates a Delete action that marks an entry as deleted.
 */
export const deleteEntry: HostFunctionImpl = (context, inputPtr, inputLen) => {
  const { callContext, instance } = context;
  const storage = getStorageProvider();

  // Deserialize and validate input
  const input = deserializeTypedFromWasm(
    instance, inputPtr, inputLen,
    validateWasmDeleteInput, 'WasmDeleteInput'
  );

  // Get action being deleted
  const deletesAction = storage.getAction(input.deletes_action_hash);
  if (!deletesAction || !isEntryAction(deletesAction)) {
    throw new Error("Action to delete not found or not an entry-creating action");
  }

  const deletesEntryHash = deletesAction.entryHash;

  const [dnaHash, agentPubKey] = callContext.cellId;
  const chainHead = storage.getChainHead(dnaHash, agentPubKey);

  const actionSeq = chainHead ? chainHead.actionSeq + 1 : 3;
  const prevActionHash = chainHead ? chainHead.actionHash : null;
  const timestampMicros = Date.now() * 1000; // Microseconds as number for serialization
  const timestampBigInt = BigInt(timestampMicros); // BigInt for storage

  // Pre-commit sys validation: timestamp must not precede the chain head
  checkPrevTimestamp(timestampMicros, chainHead);

  // Build action using type-safe builder (ensures correct field ordering for serialization)
  const serializableAction = buildDeleteAction({
    author: agentPubKey,
    timestamp: timestampMicros,
    action_seq: actionSeq,
    prev_action: prevActionHash!,
    deletes_address: input.deletes_action_hash,
    deletes_entry_address: deletesEntryHash,
  });

  // Serialize action for both hashing and signing (same bytes)
  const serializedAction = serializeAction(serializableAction);

  // Compute action hash using Blake2b on serialized bytes
  const actionHash = computeActionHashV2(serializableAction);

  // Sign the serialized action bytes (NOT the hash - Holochain signs the Action struct)
  const signature = signAction(agentPubKey, serializedAction);

  // Build Delete action for storage (uses BigInt timestamp)
  const action: DeleteAction = {
    actionHash,
    actionSeq,
    author: agentPubKey,
    timestamp: timestampBigInt,
    prevActionHash,
    actionType: "Delete",
    signature,
    deletesActionHash: input.deletes_action_hash,
    deletesEntryHash,
  };

  storage.putAction(action, dnaHash, agentPubKey);
  storage.updateChainHead(dnaHash, agentPubKey, actionSeq, actionHash, timestampBigInt);

  // Track record for publishing after transaction commits (no entry for delete)
  if (!callContext.pendingRecords) {
    callContext.pendingRecords = [];
  }
  callContext.pendingRecords.push({ action });

  return serializeResult(instance, actionHash);
};
