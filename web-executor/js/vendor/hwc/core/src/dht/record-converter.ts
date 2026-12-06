/**
 * Record Converter
 *
 * Converts between storage format (StoredAction, StoredEntry) and
 * @holochain/client format (Record, SignedActionHashed) for publishing.
 *
 * Holochain 0.7 splits `Action` into `{ header, data }` (see
 * `../types/holochain-serialization.ts`, Task 9) and removed the
 * rate-limiting `weight` field entirely. Rather than hand-assembling that
 * shape here (and risking a field-order mistake that only shows up as a
 * signature-verification failure downstream), this module builds actions via
 * `../types/holochain-serialization.ts`'s `build*Action` functions, which are
 * already the single source of truth for correct field order.
 */

import {
  HoloHashType,
  hashFrom32AndType,
  type Action,
  type AgentPubKey,
  type Entry,
  type Record,
  type SignedActionHashed,
  type ActionHashed,
  type Signature,
  type RecordEntry,
} from "@holochain/client";

import { decode } from "@msgpack/msgpack";
import { buildAgentValidationPkgAction, buildAppEntryType, buildCreateAction, buildCreateLinkAction, buildDeleteAction, buildDeleteLinkAction, buildDnaAction, buildInitZomesCompleteAction, buildUpdateAction } from "../types/holochain-serialization.ts";
import type { EntryType } from "../types/holochain-serialization.ts";

import type {
  StoredAction,
  StoredEntry,
  AppEntryType,
  CreateAction,
  UpdateAction,
  DeleteAction,
  CreateLinkAction,
  DeleteLinkAction,
  DnaAction,
  AgentValidationPkgAction,
  InitZomesCompleteAction,
} from "../storage/types.ts";

/**
 * Ensure a hash is 39 bytes (3 prefix + 32 core + 4 location).
 * Storage may hold 32-byte raw keys; HoloHash deserialization requires 39.
 */
function ensureAgentPubKey(raw: Uint8Array): AgentPubKey {
  if (raw.length === 39) return raw as AgentPubKey;
  return hashFrom32AndType(raw.slice(0, 32), HoloHashType.Agent) as AgentPubKey;
}

/**
 * Convert storage's `AppEntryType | null` (no `visibility` field - the
 * storage layer doesn't currently track entry visibility) to the wire
 * `EntryType`. Always `"Public"`, matching the previous (0.6-era)
 * behavior; the storage layer would need a visibility field before this
 * could report `"Private"`.
 */
function entryTypeFromStored(
  entryType: AppEntryType | 'CapClaim' | 'CapGrant' | null
): EntryType {
  if (!entryType) return "AgentPubKey";
  // Capability entries store the unit-variant marker directly.
  if (entryType === "CapClaim" || entryType === "CapGrant") return entryType;
  return buildAppEntryType({
    entry_index: entryType.entry_index,
    zome_index: entryType.zome_id,
    visibility: entryType.visibility ?? 'Public',
  });
}

/**
 * Convert a stored action to @holochain/client Action format.
 *
 * This handles the transformation from storage format (actionType: "Create")
 * to wire format (`{ header, data: { type: "Create", ... } }`).
 */
export function storedActionToClientAction(stored: StoredAction): Action {
  // @holochain/client expects timestamp as number, our storage uses bigint
  const timestamp =
    typeof stored.timestamp === "bigint" ? Number(stored.timestamp) : stored.timestamp;

  // Ensure author is 39-byte AgentPubKey (storage may have 32-byte raw keys)
  const author = ensureAgentPubKey(stored.author);

  switch (stored.actionType) {
    case "Create": {
      const s = stored as CreateAction;
      return buildCreateAction({
        author,
        timestamp,
        action_seq: s.actionSeq,
        prev_action: s.prevActionHash!,
        entry_type: entryTypeFromStored(s.entryType),
        entry_hash: s.entryHash,
      }) as unknown as Action;
    }

    case "Update": {
      const s = stored as UpdateAction;
      return buildUpdateAction({
        author,
        timestamp,
        action_seq: s.actionSeq,
        prev_action: s.prevActionHash!,
        original_action_address: s.originalActionHash,
        original_entry_address: s.originalEntryHash,
        entry_type: entryTypeFromStored(s.entryType),
        entry_hash: s.entryHash,
      }) as unknown as Action;
    }

    case "Delete": {
      const s = stored as DeleteAction;
      return buildDeleteAction({
        author,
        timestamp,
        action_seq: s.actionSeq,
        prev_action: s.prevActionHash!,
        deletes_address: s.deletesActionHash,
        deletes_entry_address: s.deletesEntryHash,
      }) as unknown as Action;
    }

    case "CreateLink": {
      const s = stored as CreateLinkAction;
      return buildCreateLinkAction({
        author,
        timestamp,
        action_seq: s.actionSeq,
        prev_action: s.prevActionHash!,
        base_address: s.baseAddress,
        target_address: s.targetAddress,
        zome_index: s.zomeIndex,
        link_type: s.linkType,
        tag: s.tag,
      }) as unknown as Action;
    }

    case "DeleteLink": {
      const s = stored as DeleteLinkAction;
      return buildDeleteLinkAction({
        author,
        timestamp,
        action_seq: s.actionSeq,
        prev_action: s.prevActionHash!,
        base_address: s.baseAddress,
        link_add_address: s.linkAddAddress,
      }) as unknown as Action;
    }

    // Genesis action types
    case "Dna": {
      const s = stored as DnaAction;
      return buildDnaAction({
        author: ensureAgentPubKey(s.author),
        timestamp,
        dna_hash: s.dnaHash,
      }) as unknown as Action;
    }

    case "AgentValidationPkg": {
      const s = stored as AgentValidationPkgAction;
      return buildAgentValidationPkgAction({
        author,
        timestamp,
        action_seq: s.actionSeq,
        prev_action: s.prevActionHash!,
        membrane_proof: s.membraneProof,
      }) as unknown as Action;
    }

    case "InitZomesComplete": {
      const s = stored as InitZomesCompleteAction;
      return buildInitZomesCompleteAction({
        author,
        timestamp,
        action_seq: s.actionSeq,
        prev_action: s.prevActionHash!,
      }) as unknown as Action;
    }

    default: {
      // TypeScript exhaustiveness check - should never reach here
      const _exhaustiveCheck: never = stored;
      throw new Error(
        `Unsupported action type for conversion: ${(_exhaustiveCheck as StoredAction).actionType}`
      );
    }
  }
}

/**
 * Convert a stored entry to @holochain/client Entry format
 *
 * Entries are stored as raw msgpack bytes; convert to Entry union type.
 *
 * Rust Entry struct: `{ entry_type: EntryType, entry: ... }` (a plain
 * two-field struct, not a tagged enum):
 * - Agent -> { "entry_type": "Agent", "entry": <agent_pubkey> }
 * - App -> { "entry_type": "App", "entry": <bytes> }
 */
export function storedEntryToClientEntry(stored: StoredEntry): Entry {
  // StoredEntry has entryType that tells us what kind of entry
  if (stored.entryType === "Agent") {
    // Agent entry
    return { entry_type: "Agent", entry: stored.entryContent } as Entry;
  }

  if (stored.entryType === "CapClaim" || stored.entryType === "CapGrant") {
    // Capability entries store the msgpack-encoded struct; decode it back
    // to the map so `Entry::CapGrant`/`Entry::CapClaim` re-serialize
    // identically to what the guest sent.
    return {
      entry_type: stored.entryType,
      entry: decode(stored.entryContent),
    } as unknown as Entry;
  }

  // App entries
  return { entry_type: "App", entry: stored.entryContent } as Entry;
}

/**
 * Convert a stored entry to RecordEntry format for building a Record.
 *
 * `undefined` (no stored entry) maps to Rust's `RecordEntry::NA` variant,
 * which `produce-ops.ts`'s `opEntryFromRecordEntry` (a faithful port of
 * Rust's `record_entry_to_op_entry`) maps to `OpEntry::ActionOnly` - correct
 * for actions with no associated entry at all (`Dna`, `Delete`,
 * `CreateLink`, etc.).
 *
 * Wire form: `RecordEntry` (`holochain_integrity_types::record`, no
 * `#[serde]` attributes) has variants `Present(Entry)`, `Hidden`, `NA`,
 * `NotStored` - there is no `NotApplicable` variant in Rust. `Present` is a
 * newtype variant, externally tagged as `{ Present: entry }`; `Hidden`/`NA`/
 * `NotStored` are unit variants, which serde's default externally-tagged
 * representation serializes as a bare string (`"NA"`), not a `{ NA: null }`
 * map - confirmed against real Rust-generated msgpack fixtures for the
 * sibling `EntryVisibility` enum (same no-attribute derive style) in
 * `test/serialization-fixtures.test.ts`, and already the convention used by
 * `ribosome/host-fn/get.ts` and `must_get_valid_record.ts` for reading
 * `RecordEntry` off the wire. `@holochain/client` 0.21.0's own `RecordEntry`
 * TS type has both quirks - it spells the variant `NotApplicable` instead of
 * `NA`, and it declares even the unit variants as `{ Variant: void }` maps -
 * so the wire-correct string can't be assigned without a cast (matching this
 * codebase's established cast-with-comment pattern for other client-js
 * gaps, e.g. `op-serialization.ts`'s `opEntryToWireForm`).
 *
 * Known gap: for a `Create`/`Update` action whose entry is private and not
 * disclosed, Rust would report `RecordEntry::Hidden` (-> `OpEntry::Hidden`)
 * rather than `NA` (-> `OpEntry::ActionOnly`) - but the storage layer
 * doesn't currently track entry visibility (no field on
 * `StoredAction`/`StoredEntry`), so this function can't distinguish "no
 * entry exists" from "entry exists but is private" and always reports `NA`
 * when no `StoredEntry` is passed. This only diverges from Rust for a
 * private, undisclosed entry on a `Create`/`Update` action - a case that
 * doesn't arise from today's storage layer (entries are always treated as
 * `"Public"`, see `entryTypeFromStored` above), so it's not exercised in
 * practice yet.
 */
export function storedEntryToRecordEntry(stored: StoredEntry | undefined): RecordEntry {
  if (!stored) {
    return "NA" as unknown as RecordEntry;
  }

  const entry = storedEntryToClientEntry(stored);
  return { Present: entry };
}

/**
 * Build a @holochain/client Record from stored action and entry
 *
 * This is the format required by produceOpsFromRecord.
 */
export function buildRecord(
  storedAction: StoredAction,
  storedEntry: StoredEntry | undefined
): Record {
  const action = storedActionToClientAction(storedAction);

  const actionHashed: ActionHashed = {
    hash: storedAction.actionHash,
    content: action,
  };

  const signedActionHashed: SignedActionHashed = {
    hashed: actionHashed,
    signature: storedAction.signature as Signature,
  };

  const recordEntry = storedEntryToRecordEntry(storedEntry);

  return {
    signed_action: signedActionHashed,
    entry: recordEntry,
  };
}

/**
 * Build records for a batch of stored actions
 *
 * @param actions - Array of stored actions with their entries
 * @returns Array of Records ready for publishing
 */
export function buildRecords(
  actions: Array<{ action: StoredAction; entry?: StoredEntry }>
): Record[] {
  return actions.map(({ action, entry }) => buildRecord(action, entry));
}

/**
 * Build SignedActionHashed array from stored actions
 *
 * This is used for post_commit callback which receives Vec<SignedActionHashed>
 *
 * @param actions - Array of stored actions
 * @returns Array of SignedActionHashed
 */
export function buildSignedActionHashedArray(
  actions: Array<{ action: StoredAction; entry?: StoredEntry }>
): SignedActionHashed[] {
  return actions.map(({ action }) => {
    const clientAction = storedActionToClientAction(action);
    return {
      hashed: {
        hash: action.actionHash,
        content: clientAction,
      },
      signature: action.signature as Signature,
    };
  });
}
