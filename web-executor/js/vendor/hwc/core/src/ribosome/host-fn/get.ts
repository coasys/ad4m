/**
 * get host function
 *
 * Retrieves a record from the source chain or DHT using cascade pattern.
 * Order: Local storage → Network cache → Network
 */

import type { HostFunctionImpl } from "./base.ts";
import { deserializeTypedFromWasm, serializeResult } from "../serialization.ts";
import { getStorageProvider } from "../../storage/storage-provider.ts";
import { toHolochainAction } from "./action-serialization.ts";
import { Cascade, getNetworkCache, getNetworkService, getGetStrategyMode } from "../../network/index.ts";
import type { Record as HolochainRecord } from "../holochain-types.ts";
import { isStoredDeleteAction } from "../../storage/types.ts";
import type { StoredAction } from "../../storage/types.ts";
import type { WireAction, RecordEntry, GetStrategy } from "../../types/holochain-types.ts";
import { validateWasmGetInputArray } from "../wasm-io-types.ts";
import { normalizeEntryBytes } from "./entry-utils.ts";
import { encodeHashToBase64 } from "../../types/holochain-types.ts";


/**
 * Process a single get input and return the record or null
 */
function processGetInput(
  input: { any_dht_hash: Uint8Array; get_options?: unknown },
  dnaHash: Uint8Array,
  agentPubKey: Uint8Array,
  storage: ReturnType<typeof getStorageProvider>,
  cascade: Cascade,
  inputIndex: number
): HolochainRecord | null {
  const { any_dht_hash } = input;

  // Resolve GetStrategy: compatibility mode forces Network
  let strategy: GetStrategy | undefined;
  const opts = input.get_options as { strategy?: GetStrategy } | undefined;
  if (opts?.strategy && getGetStrategyMode() === 'honor') {
    strategy = opts.strategy;
  }

  // Detect hash type based on prefix
  const hashType = any_dht_hash[0] === 132 && any_dht_hash[1] === 33 ? 'ENTRY' :
                   any_dht_hash[0] === 132 && any_dht_hash[1] === 41 ? 'ACTION' :
                   any_dht_hash[0] === 132 && any_dht_hash[1] === 32 ? 'AGENT' : 'UNKNOWN';

  // Try cascade: local → cache → network
  const networkRecord = cascade.fetchRecord(dnaHash, any_dht_hash, undefined, strategy);

  if (!networkRecord) {
    return null;
  }

  // Check if this action has been deleted
  const deleteActions = storage.queryActions(dnaHash, agentPubKey, { actionType: 'Delete' });

  if (deleteActions && deleteActions.length > 0) {
    const actionHash = networkRecord.signed_action.hashed.hash;
    const isDeleted = deleteActions.some((storedAction: StoredAction) => {
      if (isStoredDeleteAction(storedAction)) {
        const deletesHash = storedAction.deletesActionHash;
        if (deletesHash && deletesHash.length === actionHash.length) {
          return deletesHash.every((byte: number, i: number) => byte === actionHash[i]);
        }
      }
      return false;
    });

    if (isDeleted) {
      return null;
    }
  }

  // Convert action format if needed
  const action = networkRecord.signed_action.hashed.content;
  let actionContent: WireAction;
  const localActionType = (action as unknown as StoredAction).actionType;
  if (typeof localActionType === 'string') {
    actionContent = toHolochainAction(action as unknown as StoredAction);
  } else {
    actionContent = action as unknown as WireAction;
  }

  // Build entry from network record
  // Rust RecordEntry unit variants serialize as strings in msgpack: "NA", "Hidden", "NotStored"
  let entry: RecordEntry = "NA" as unknown as RecordEntry;
  const recordEntry = networkRecord.entry;
  if (recordEntry && typeof recordEntry === 'object' && 'Present' in recordEntry) {
    const presentEntry = recordEntry.Present;
    if (presentEntry) {
      const normalizedEntry = normalizeEntryBytes(presentEntry);
      entry = { Present: normalizedEntry } as RecordEntry;
    }
  }

  const record: HolochainRecord = {
    signed_action: {
      hashed: {
        content: actionContent as unknown as HolochainRecord['signed_action']['hashed']['content'],
        hash: networkRecord.signed_action.hashed.hash,
      },
      signature: networkRecord.signed_action.signature,
    },
    entry: entry as unknown as HolochainRecord['entry'],
  };

  return record;
}

/**
 * get host function implementation
 *
 * Uses Cascade pattern: local storage → network cache → network
 * Handles batch queries - processes ALL inputs and returns Vec<Option<Record>>
 */
export const get: HostFunctionImpl = (context, inputPtr, inputLen) => {
  const { callContext, instance } = context;
  const storage = getStorageProvider();

  // Deserialize and validate input - it's an array of GetInput objects
  const inputs = deserializeTypedFromWasm(
    instance, inputPtr, inputLen,
    validateWasmGetInputArray, 'WasmGetInput[]'
  );

  const [dnaHash, agentPubKey] = callContext.cellId;

  // Create cascade for this lookup
  const cascade = new Cascade(storage, getNetworkCache(), getNetworkService());

  // Process ALL inputs and collect results
  // HDK expects Vec<Option<Record>> - one Option<Record> per input
  const allResults = inputs.map((input, index) =>
    processGetInput(input, dnaHash, agentPubKey, storage, cascade, index)
  );

  return serializeResult(instance, allResults);
};
