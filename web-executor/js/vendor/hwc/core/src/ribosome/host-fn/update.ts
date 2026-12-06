/**
 * update host function
 *
 * Updates an existing entry on the source chain.
 */

import type { HostFunctionImpl } from "./base.ts";
import { deserializeTypedFromWasm, serializeResult } from "../serialization.ts";
import { getStorageProvider } from "../../storage/storage-provider.ts";
import { isEntryAction } from "../../storage/types.ts";
import type { UpdateAction, StoredEntry, ChainHead } from "../../storage/types.ts";
import { validateWasmUpdateInput } from "../wasm-io-types.ts";
import { computeAppEntryHash, computeActionHashV2, serializeAction } from "../../hash/index.ts";
import { buildUpdateAction, buildAppEntryType } from "../../types/holochain-serialization.ts";
import { signAction } from "../../signing/index.ts";
import { checkEntrySize, checkPrevTimestamp } from "../sys-validate.ts";

/**
 * update host function implementation
 *
 * Creates an Update action and stores the new entry content.
 */
export const update: HostFunctionImpl = (context, inputPtr, inputLen) => {
  const { callContext, instance } = context;
  const storage = getStorageProvider();

  // Deserialize and validate input
  const input = deserializeTypedFromWasm(
    instance, inputPtr, inputLen,
    validateWasmUpdateInput, 'WasmUpdateInput'
  );

  // Extract entry content from validated input
  const entryContent = input.entry.entry;

  // Pre-commit sys validation: entry size limit (checked, not constructed)
  checkEntrySize(entryContent);

  // Hash the new entry - App entries hash the serialized Entry enum { entry_type: "App", entry: content }
  const entryHash = computeAppEntryHash(entryContent);

  // Get original action to retrieve original entry hash and type.
  // The new entry type is taken from the original action so it always equals
  // the original's -- Holochain rejects an Update whose entry type differs
  // (UpdateTypeMismatch), and deriving it here makes that hold by construction.
  const originalAction = storage.getAction(input.original_action_address);
  if (!originalAction || !isEntryAction(originalAction)) {
    throw new Error("Original action not found or not an entry-creating action");
  }

  if (!originalAction.entryType) {
    throw new Error("Original action has no app entry type; cannot update it");
  }
  const originalEntryHash = originalAction.entryHash;
  const zomeIndex = originalAction.entryType.zome_id;
  const entryDefIndex = originalAction.entryType.entry_index;

  const [dnaHash, agentPubKey] = callContext.cellId;
  const chainHead = storage.getChainHead(dnaHash, agentPubKey);

  const actionSeq = chainHead ? chainHead.actionSeq + 1 : 3;
  const prevActionHash = chainHead ? chainHead.actionHash : null;
  const timestampMicros = Date.now() * 1000; // Microseconds as number for serialization
  const timestampBigInt = BigInt(timestampMicros); // BigInt for storage

  // Pre-commit sys validation: timestamp must not precede the chain head
  checkPrevTimestamp(timestampMicros, chainHead);

  // Build serializable entry type for action
  const serializableEntryType = buildAppEntryType({
    entry_index: entryDefIndex,
    zome_index: zomeIndex,
    visibility: originalAction.entryType.visibility ?? "Public",
  });

  // Build action using type-safe builder (ensures correct field ordering for serialization)
  const serializableAction = buildUpdateAction({
    author: agentPubKey,
    timestamp: timestampMicros,
    action_seq: actionSeq,
    prev_action: prevActionHash!,
    original_action_address: input.original_action_address,
    original_entry_address: originalEntryHash,
    entry_type: serializableEntryType,
    entry_hash: entryHash,
  });

  // Serialize action for both hashing and signing (same bytes)
  const serializedAction = serializeAction(serializableAction);

  // Compute action hash using Blake2b on serialized bytes
  const actionHash = computeActionHashV2(serializableAction);

  // Sign the serialized action bytes (NOT the hash - Holochain signs the Action struct)
  const signature = signAction(agentPubKey, serializedAction);

  // Build Update action for storage (uses BigInt timestamp)
  const action: UpdateAction = {
    actionHash,
    actionSeq,
    author: agentPubKey,
    timestamp: timestampBigInt,
    prevActionHash,
    actionType: "Update",
    signature,
    entryHash,
    entryType: {
      zome_id: zomeIndex,
      entry_index: entryDefIndex,
    },
    originalActionHash: input.original_action_address,
    originalEntryHash,
  };

  // Store new entry content
  const entry: StoredEntry = {
    entryHash,
    entryContent: entryContent,
    entryType: {
      zome_id: zomeIndex,
      entry_index: entryDefIndex,
    },
  };

  storage.putEntry(entry, dnaHash, agentPubKey);
  storage.putAction(action, dnaHash, agentPubKey);
  storage.updateChainHead(dnaHash, agentPubKey, actionSeq, actionHash, timestampBigInt);

  // Track record for publishing after transaction commits
  if (!callContext.pendingRecords) {
    callContext.pendingRecords = [];
  }
  callContext.pendingRecords.push({ action, entry });

  return serializeResult(instance, actionHash);
};
