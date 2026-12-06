/**
 * create host function
 *
 * Creates a new entry on the source chain with full persistence.
 */

import type { HostFunctionImpl } from "./base.ts";
import { deserializeTypedFromWasm, serializeResult } from "../serialization.ts";
import { getStorageProvider } from "../../storage/storage-provider.ts";
import type { CreateAction, StoredEntry, AppEntryType } from "../../storage/types.ts";
import { validateWasmCreateInput } from "../wasm-io-types.ts";
import type { WasmCreateInput } from "../wasm-io-types.ts";
import { encode } from "@msgpack/msgpack";
import { computeAppEntryHash, computeEntryHash, computeActionHashV2, serializeAction } from "../../hash/index.ts";
import { buildCreateAction, buildAppEntryType } from "../../types/holochain-serialization.ts";
import type { EntryType, EntryVisibility } from "../../types/holochain-serialization.ts";
import { signAction } from "../../signing/index.ts";
import { checkEntrySize, checkPrevTimestamp } from "../sys-validate.ts";

/**
 * create host function implementation
 *
 * Stores entry and action in source chain storage.
 * All operations are queued in transaction and committed by ribosome.
 */
export const create: HostFunctionImpl = (context, inputPtr, inputLen) => {
  const { instance, callContext } = context;
  const storage = getStorageProvider();

  // Deserialize and validate create input
  const input = deserializeTypedFromWasm(
    instance, inputPtr, inputLen,
    validateWasmCreateInput, 'WasmCreateInput'
  );

  // Extract entry content from the validated structure. App/Agent entries
  // carry msgpack bytes; CapClaim/CapGrant carry the decoded entry map,
  // which we store re-encoded as bytes.
  const entryContent =
    input.entry.entry instanceof Uint8Array
      ? input.entry.entry
      : new Uint8Array(encode(input.entry.entry));

  // Pre-commit sys validation: entry size limit (checked, not constructed)
  checkEntrySize(entryContent);

  // Hash the entry - hashes the serialized Entry enum { entry_type, entry }
  const entryHash =
    input.entry.entry_type === 'App'
      ? computeAppEntryHash(entryContent)
      : computeEntryHash(input.entry.entry_type, input.entry.entry);

  // Get current chain head (synchronous with StorageProvider interface)
  const [dnaHash, agentPubKey] = callContext.cellId;
  const chainHead = storage.getChainHead(dnaHash, agentPubKey);

  // Increment sequence from chain head, or start at 3 for new chain
  const actionSeq = chainHead ? chainHead.actionSeq + 1 : 3;
  const prevActionHash = chainHead ? chainHead.actionHash : null;
  const timestampMicros = Date.now() * 1000; // Microseconds as number for serialization
  const timestampBigInt = BigInt(timestampMicros); // BigInt for storage

  // Pre-commit sys validation: timestamp must not precede the chain head
  checkPrevTimestamp(timestampMicros, chainHead);

  // Extract entry type from entry_location for storage format. Capability
  // entries arrive as the bare strings "CapClaim"/"CapGrant" (externally
  // tagged unit variants) and store under the same marker.
  const entryType: AppEntryType | 'CapClaim' | 'CapGrant' =
    typeof input.entry_location === 'string'
      ? input.entry_location
      : {
          zome_id: input.entry_location.App.zome_index,
          entry_index: input.entry_location.App.entry_def_index,
        };

  // The action's declared visibility must match the zome's entry def — a
  // private entry written as Public fails EntryVisibility sys validation
  // on real conductors. Store it too so read-backs reconstruct the action.
  const entryVisibility =
    typeof entryType === 'string'
      ? 'Public'
      : (((callContext.dnaManifest?.integrity_zomes?.find((z: any) => z.index === entryType.zome_id)
          ?? callContext.dnaManifest?.integrity_zomes?.[entryType.zome_id])
          ?.entryDefs?.[entryType.entry_index] as { visibility?: EntryVisibility } | undefined)
          ?.visibility ?? 'Public');
  if (typeof entryType !== 'string') entryType.visibility = entryVisibility;

  const serializableEntryType =
    typeof entryType === 'string'
      ? (entryType as EntryType)
      : buildAppEntryType({
          entry_index: entryType.entry_index,
          zome_index: entryType.zome_id,
          visibility: entryVisibility,
        });

  // Build action using type-safe builder (ensures correct field ordering for serialization)
  const serializableAction = buildCreateAction({
    author: agentPubKey,
    timestamp: timestampMicros,
    action_seq: actionSeq,
    prev_action: prevActionHash!,
    entry_type: serializableEntryType,
    entry_hash: entryHash,
  });

  // Serialize action for both hashing and signing (same bytes)
  const serializedAction = serializeAction(serializableAction);

  // Compute action hash using Blake2b on serialized bytes
  const actionHash = computeActionHashV2(serializableAction);

  // Sign the serialized action bytes (NOT the hash - Holochain signs the Action struct)
  const signature = signAction(agentPubKey, serializedAction);

  // Build Create action for storage (uses BigInt timestamp)
  const action: CreateAction = {
    actionHash,
    actionSeq,
    author: agentPubKey,
    timestamp: timestampBigInt,
    prevActionHash,
    actionType: 'Create',
    signature,
    entryHash,
    entryType,
  };

  // Store entry content
  const entry: StoredEntry = {
    entryHash,
    entryContent: entryContent,
    entryType: entryType,
  };

  // These are synchronous when transaction is active (just buffer in memory)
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
