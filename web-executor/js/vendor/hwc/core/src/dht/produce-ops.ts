/**
 * Produce ChainOps from Records (Holochain 0.7)
 *
 * This module implements the logic for generating `ChainOp`s from a source
 * chain `Record`, ported faithfully from Rust's `produce_ops_from_record`:
 * `holochain/crates/holochain_types/src/op.rs` (tag `holochain-0.7.0-rc.5`).
 */

import type {
  Action,
  Entry,
  Record,
  RecordEntry,
  Signature,
  SignedAction,
} from "@holochain/client";

import { ChainOpType, actionToOpTypes, opEntryActionOnly, opEntryHidden, opEntryPresent } from "./dht-op-types.ts";
import type { ChainOp, OpEntry } from "./dht-op-types.ts";

// ============================================================================
// Record accessors
// ============================================================================

/**
 * Extract the entry from a Record, if disclosed.
 *
 * `Record.entry` (client-js `RecordEntry`) is `{ Present: Entry }` when the
 * entry is included. For "no entry" this module accepts either shape a
 * caller may hand it: the extension's internal object-keyed transport form
 * (`{ Hidden }` / `{ NA }` / `{ NotStored }`, from `transportedRecordToRecord`
 * in `packages/extension`) or Rust's actual bare-string wire form (`"Hidden"`
 * / `"NA"` / `"NotStored"`, e.g. `record-converter.ts`'s `buildRecord()`
 * output) - all treated as "no entry" for the purpose of the
 * `CreateEntry`-skip check below, mirroring Rust's `RecordEntry::as_option()`.
 * (The distinction *between* those three states matters for `OpEntry` - see
 * `opEntryFromRecordEntry`.)
 */
function extractEntryFromRecord(record: Record): Entry | undefined {
  const recordEntry = record.entry;
  if (recordEntry && typeof recordEntry === "object" && "Present" in recordEntry) {
    return (recordEntry as { Present: Entry }).Present;
  }
  return undefined;
}

function getActionFromRecord(record: Record): Action {
  return record.signed_action.hashed.content;
}

function getSignatureFromRecord(record: Record): Signature {
  return record.signed_action.signature;
}

// ============================================================================
// Op Production
// ============================================================================

/**
 * Map a `Record`'s `RecordEntry` to the `OpEntry` an entry-carrying
 * `ChainOp` variant carries.
 *
 * Ported faithfully from `record_entry_to_op_entry`
 * (`holochain/crates/holochain/src/core/sys_validate.rs`, tag
 * `holochain-0.7.0-rc.5`; duplicated verbatim in `sys_validation_workflow.rs`
 * and `dht_store/reads.rs`):
 *
 * ```rust
 * fn record_entry_to_op_entry(entry: RecordEntry) -> OpEntry {
 *     match entry {
 *         RecordEntry::Present(e) => OpEntry::Present(e),
 *         RecordEntry::Hidden => OpEntry::Hidden,
 *         RecordEntry::NA | RecordEntry::NotStored => OpEntry::ActionOnly,
 *     }
 * }
 * ```
 *
 * Note this maps purely off the `RecordEntry` slot, not the action type:
 * for an action with no associated entry (e.g. `Dna`, `Delete`,
 * `CreateLink`) the record's entry slot is itself "no entry" (Rust `NA`),
 * which this correctly collapses to `ActionOnly` without needing to inspect
 * the action separately.
 *
 * Accepts either shape callers may pass (see `extractEntryFromRecord`
 * above): the object-keyed transport form (`{ Hidden }` / `{ NA }` /
 * `{ NotStored }`) or Rust's bare-string wire form (`"Hidden"` / `"NA"` /
 * `"NotStored"`) - `record-converter.ts`'s `buildRecord()` emits the latter,
 * and `genesis.test.ts` feeds that output straight into
 * `produceOpsFromRecord()`, so this must not assume `record.entry` is
 * always an object.
 */
function opEntryFromRecordEntry(recordEntry: RecordEntry): OpEntry {
  if (typeof recordEntry === "string") {
    return recordEntry === "Hidden" ? opEntryHidden() : opEntryActionOnly();
  }
  if ("Present" in recordEntry) {
    return opEntryPresent(recordEntry.Present);
  }
  if ("Hidden" in recordEntry) {
    return opEntryHidden();
  }
  // NA | NotStored -> ActionOnly
  return opEntryActionOnly();
}

/**
 * Build a single `ChainOp` for `opType` from a record's signed action and
 * `OpEntry`. Mirrors Rust's `ChainOp::from_type`.
 */
function buildChainOp(opType: ChainOpType, signedAction: SignedAction, opEntry: OpEntry): ChainOp {
  switch (opType) {
    case ChainOpType.CreateRecord:
      return { type: ChainOpType.CreateRecord, signedAction, opEntry };
    case ChainOpType.CreateEntry:
      return { type: ChainOpType.CreateEntry, signedAction, opEntry };
    case ChainOpType.AgentActivity:
      return { type: ChainOpType.AgentActivity, signedAction };
    case ChainOpType.UpdateEntry:
      return { type: ChainOpType.UpdateEntry, signedAction, opEntry };
    case ChainOpType.UpdateRecord:
      return { type: ChainOpType.UpdateRecord, signedAction, opEntry };
    case ChainOpType.DeleteEntry:
      return { type: ChainOpType.DeleteEntry, signedAction };
    case ChainOpType.DeleteRecord:
      return { type: ChainOpType.DeleteRecord, signedAction };
    case ChainOpType.CreateLink:
      return { type: ChainOpType.CreateLink, signedAction };
    case ChainOpType.DeleteLink:
      return { type: ChainOpType.DeleteLink, signedAction };
  }
}

/**
 * Produce all `ChainOp`s for a `Record`.
 *
 * Ported faithfully from Rust's `produce_ops_from_record`
 * (`holochain_types::op`, tag `holochain-0.7.0-rc.5`):
 *
 * ```rust
 * for op_type in action_to_op_types(action) {
 *     if op_type == ChainOpType::CreateEntry && entry.is_none() {
 *         continue;
 *     }
 *     ...
 * }
 * ```
 *
 * `CreateEntry` is the *only* op type skipped outright when the entry isn't
 * available - `UpdateEntry` and `UpdateRecord` are still produced (with
 * whatever `OpEntry` `opEntryFromRecordEntry` maps the record's `RecordEntry`
 * to - `Hidden` or `ActionOnly`, per that state) even when the record's
 * entry is absent.
 */
export function produceOpsFromRecord(record: Record): ChainOp[] {
  const action = getActionFromRecord(record);
  const signature = getSignatureFromRecord(record);
  const entry = extractEntryFromRecord(record);
  const signedAction: SignedAction = { data: action, signature };
  const opEntry = opEntryFromRecordEntry(record.entry);

  const ops: ChainOp[] = [];
  for (const opType of actionToOpTypes(action)) {
    if (opType === ChainOpType.CreateEntry && entry === undefined) {
      continue;
    }
    ops.push(buildChainOp(opType, signedAction, opEntry));
  }
  return ops;
}
