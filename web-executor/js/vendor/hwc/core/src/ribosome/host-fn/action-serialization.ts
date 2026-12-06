/**
 * Action Serialization Utilities
 *
 * Converts the internal storage-format action (`StorageAction` from
 * `../../storage/types` - flat, camelCase, string-literal `actionType`) into
 * the Holochain wire format that WASM guest code (HDK) expects to
 * deserialize: Holochain 0.7's `{ header, data }` split, with `data`
 * internally tagged (`{"type": "Create", ...fields}`) and no `weight` field
 * anywhere.
 *
 * Reuses the `build*Action` constructors and `orderedHeader`/`orderedData`
 * helpers from `../../types/holochain-serialization` (the same ones used to
 * build and sign source-chain actions) rather than re-deriving the wire
 * shape here - there is exactly one place that knows the 0.7 field order.
 */

import { hashFrom32AndType, HoloHashType, type Action as HolochainAction } from '@holochain/client';
import type { Action as StorageAction, AppEntryType } from '../../storage/types.ts';
import { buildDnaAction, buildAgentValidationPkgAction, buildInitZomesCompleteAction, buildCreateAction, buildUpdateAction, buildDeleteAction, buildCreateLinkAction, buildDeleteLinkAction, buildAppEntryType, orderedHeader, orderedData } from '../../types/holochain-serialization.ts';
import type { EntryType } from '../../types/holochain-serialization.ts';

/**
 * Convert a 32-byte raw hash to its 39-byte prefixed form; a hash that is
 * already 39 bytes is passed through unchanged.
 */
function toPrefixed(hash: Uint8Array, type: HoloHashType): Uint8Array {
  return hash.length === 39 ? hash : hashFrom32AndType(hash.slice(0, 32), type);
}

/**
 * Convert the storage-format `AppEntryType | null` into the wire-format
 * `EntryType` ("AgentPubKey" for the null/agent-entry case, `{ App: {...} }`
 * for app entries).
 */
function toWireEntryType(entryType: AppEntryType | null): EntryType {
  return entryType
    ? buildAppEntryType({
        entry_index: entryType.entry_index,
        zome_index: entryType.zome_id,
        visibility: entryType.visibility ?? 'Public',
      })
    : 'AgentPubKey';
}

/**
 * Convert a storage-format action to the Holochain 0.7 wire format
 * (`{ header, data }`, `data` internally tagged, no `weight` field).
 *
 * The result's field order matches what `serializeAction` would produce for
 * the equivalent `SerializableAction` (via the shared `orderedHeader`/
 * `orderedData` helpers), which matters because callers msgpack-encode this
 * object directly (see `serializeResult` call sites) rather than re-encoding
 * through `serializeAction`.
 */
export function toHolochainAction(act: StorageAction): HolochainAction {
  const authorPrefixed = toPrefixed(act.author, HoloHashType.Agent);

  // Dna has no action_seq/prev_action on the wire - handle it separately.
  if (act.actionType === 'Dna') {
    const built = buildDnaAction({
      author: authorPrefixed,
      timestamp: Number(act.timestamp),
      dna_hash: toPrefixed(act.dnaHash, HoloHashType.Dna),
    });
    return {
      header: orderedHeader(built.header),
      data: orderedData(built.data),
    } as unknown as HolochainAction;
  }

  // Every other variant has action_seq and a non-null prev_action (only the
  // genesis Dna action lacks a predecessor).
  const prevAction = act.prevActionHash!;

  const built = (() => {
    switch (act.actionType) {
      case 'AgentValidationPkg':
        return buildAgentValidationPkgAction({
          author: authorPrefixed,
          timestamp: Number(act.timestamp),
          action_seq: act.actionSeq,
          prev_action: prevAction,
          membrane_proof: act.membraneProof,
        });

      case 'InitZomesComplete':
        return buildInitZomesCompleteAction({
          author: authorPrefixed,
          timestamp: Number(act.timestamp),
          action_seq: act.actionSeq,
          prev_action: prevAction,
        });

      case 'Create':
        return buildCreateAction({
          author: authorPrefixed,
          timestamp: Number(act.timestamp),
          action_seq: act.actionSeq,
          prev_action: prevAction,
          entry_type: toWireEntryType(act.entryType),
          entry_hash: act.entryHash,
        });

      case 'Update':
        return buildUpdateAction({
          author: authorPrefixed,
          timestamp: Number(act.timestamp),
          action_seq: act.actionSeq,
          prev_action: prevAction,
          original_action_address: act.originalActionHash,
          original_entry_address: act.originalEntryHash,
          entry_type: toWireEntryType(act.entryType),
          entry_hash: act.entryHash,
        });

      case 'Delete':
        return buildDeleteAction({
          author: authorPrefixed,
          timestamp: Number(act.timestamp),
          action_seq: act.actionSeq,
          prev_action: prevAction,
          deletes_address: act.deletesActionHash,
          deletes_entry_address: act.deletesEntryHash,
        });

      case 'CreateLink':
        return buildCreateLinkAction({
          author: authorPrefixed,
          timestamp: Number(act.timestamp),
          action_seq: act.actionSeq,
          prev_action: prevAction,
          base_address: act.baseAddress,
          target_address: act.targetAddress,
          zome_index: act.zomeIndex,
          link_type: act.linkType,
          tag: act.tag,
        });

      case 'DeleteLink':
        return buildDeleteLinkAction({
          author: authorPrefixed,
          timestamp: Number(act.timestamp),
          action_seq: act.actionSeq,
          prev_action: prevAction,
          base_address: act.baseAddress,
          link_add_address: act.linkAddAddress,
        });

      default:
        throw new Error(`Unknown action type: ${(act as { actionType: string }).actionType}`);
    }
  })();

  return {
    header: orderedHeader(built.header),
    data: orderedData(built.data),
  } as unknown as HolochainAction;
}
