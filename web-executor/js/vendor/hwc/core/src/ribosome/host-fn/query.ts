/**
 * query host function
 *
 * Queries the source chain for records matching a filter.
 *
 * Honors the full ChainQueryFilter the guest sends: entry_type (App
 * zome_index/entry_index and the system entry kinds), action_type OR-set,
 * entry_hashes, sequence_range and order_descending — not only the first
 * action_type. The earlier version filtered on actionType[0] alone, which
 * let system actions (e.g. the genesis Dna action, whose record has no
 * entry) reach zomes that query for app entries.
 */

import type { HostFunctionImpl } from "./base.ts";
import { deserializeTypedFromWasm, serializeResult } from "../serialization.ts";
import { getStorageProvider } from "../../storage/storage-provider.ts";
import { isEntryAction } from "../../storage/types.ts";
import { toHolochainAction } from "./action-serialization.ts";
import { buildEntry } from "./entry-utils.ts";
import type { RecordEntry } from "../holochain-types.ts";
import { validateWasmQueryInput } from "../wasm-io-types.ts";

const hashKey = (bytes: Uint8Array | number[]): string =>
  btoa(String.fromCharCode(...(bytes instanceof Uint8Array ? bytes : new Uint8Array(bytes))));

export const query: HostFunctionImpl = (context, inputPtr, inputLen) => {
  const { callContext, instance } = context;
  const storage = getStorageProvider();

  const input = deserializeTypedFromWasm(
    instance, inputPtr, inputLen,
    validateWasmQueryInput, 'WasmQueryInput'
  );

  const [dnaHash, agentPubKey] = callContext.cellId;
  let actions = storage.queryActions(dnaHash, agentPubKey);

  // OR-set of action types.
  if (input.action_type && input.action_type.length > 0) {
    const want = new Set(input.action_type);
    actions = actions.filter((a) => want.has(a.actionType));
  }

  // OR-set of entry types: App variants compare zome_index/entry_index on
  // the action's AppEntryType; the system variants compare the entry's kind.
  if (input.entry_type && input.entry_type.length > 0) {
    const wants = input.entry_type;
    actions = actions.filter((action) => {
      for (const want of wants) {
        if (want.App) {
          if (
            isEntryAction(action) &&
            action.entryType &&
            typeof action.entryType === 'object' &&
            action.entryType.zome_id === want.App.zome_index &&
            action.entryType.entry_index === want.App.entry_index
          ) {
            return true;
          }
          continue;
        }
        const kind = (Object.keys(want) as Array<keyof typeof want>)[0];
        if (
          isEntryAction(action) &&
          action.entryHash &&
          storage.getEntry(action.entryHash)?.entryType === kind
        ) {
          return true;
        }
      }
      return false;
    });
  }

  // OR-set of entry hashes.
  if (input.entry_hashes && input.entry_hashes.length > 0) {
    const want = new Set(input.entry_hashes.map(hashKey));
    actions = actions.filter(
      (a) => isEntryAction(a) && want.has(hashKey(a.entryHash)),
    );
  }

  // Sequence range. 'Unbounded' is the default.
  const range = input.sequence_range;
  if (range && typeof range === 'object') {
    if ('ActionSeqRange' in range) {
      const [start, end] = range.ActionSeqRange;
      actions = actions.filter((a) => a.actionSeq >= start && a.actionSeq <= end);
    } else if ('ActionHashRange' in range) {
      const [startHash, endHash] = range.ActionHashRange.map(hashKey);
      const seqs = actions
        .filter((a) => {
          const k = hashKey(a.actionHash);
          return k === startHash || k === endHash;
        })
        .map((a) => a.actionSeq);
      if (seqs.length) {
        const lo = Math.min(...seqs);
        const hi = Math.max(...seqs);
        actions = actions.filter((a) => a.actionSeq >= lo && a.actionSeq <= hi);
      }
    } else if ('ActionHashTerminated' in range) {
      const [hash, n] = range.ActionHashTerminated;
      const top = actions.find((a) => hashKey(a.actionHash) === hashKey(hash));
      if (top) {
        actions = actions.filter(
          (a) => a.actionSeq <= top.actionSeq && a.actionSeq > top.actionSeq - n,
        );
      }
    }
  }

  if (input.order_descending) {
    actions = [...actions].sort((a, b) => b.actionSeq - a.actionSeq);
  }

  const records = [];
  for (const action of actions) {
    let entry = undefined;

    // Fetch entry if needed and if action has one
    if (input.include_entries !== false && "entryHash" in action && action.entryHash) {
      entry = storage.getEntry(action.entryHash);
    }

    // Build record structure with Holochain-formatted action
    // RecordEntry enum: Present(Entry) | Hidden | NA | NotStored
    let recordEntry: RecordEntry;
    if (entry) {
      // Build Entry enum variant using shared helper (internally tagged format)
      const entryVariant = buildEntry(entry.entryType, entry.entryContent);
      recordEntry = { Present: entryVariant };
    } else {
      // No entry for this action (Dna, AgentValidationPkg, InitZomesComplete, etc.)
      recordEntry = "NA";
    }

    const actionContent = toHolochainAction(action);

    const record = {
      signed_action: {
        hashed: {
          content: actionContent,
          hash: action.actionHash,
        },
        signature: action.signature,
      },
      entry: recordEntry,
    };

    records.push(record);
  }

  return serializeResult(instance, records);
};
