/**
 * Pre-commit system validation
 *
 * HWC authors its own source chain, so most of Holochain's system validation
 * holds *by construction* — host functions build action/entry hashes, sequence
 * numbers, prev_action links and signatures correctly rather than checking
 * received data. See ARCHITECTURE.md "System Validation: Constructed vs. Checked".
 *
 * The checks below are the sys-validation invariants that cannot be satisfied by
 * construction because they depend on guest input or resource limits. They are
 * run inline by the create/update/create_link/delete/delete_link host functions
 * before any record is buffered. A thrown error aborts the zome call and rolls
 * back the transaction.
 *
 * Reference: holochain/crates/holochain/src/core/sys_validate.rs
 */

import { ActionType, sliceCore32, type Signature } from "@holochain/client";
import sodium from "libsodium-wrappers";

import type { ChainHead } from "../storage/types.ts";
import type { Action } from "../types/holochain-types.ts";
import type { EntryType } from "../types/holochain-serialization.ts";
import { serializeAction } from "../types/holochain-serialization.ts";
import type { SerializableAction } from "../types/holochain-serialization.ts";
import { actionSigner } from "../signing/signing-provider.ts";
import { ChainOpType } from "../dht/dht-op-types.ts";
import type { ChainOp, OpEntry } from "../dht/dht-op-types.ts";

/**
 * 4 MB limit on App entry size.
 * Reference: sys_validate.rs MAX_ENTRY_SIZE / ENTRY_SIZE_LIMIT (4 * 1000 * 1000).
 */
export const MAX_ENTRY_SIZE = 4 * 1000 * 1000;

/**
 * 1 KB limit on LinkTag size.
 * Reference: sys_validate.rs MAX_TAG_SIZE (1000).
 */
export const MAX_TAG_SIZE = 1000;

/**
 * Check that an App entry is within the size limit.
 *
 * `entryContent` is the serialized App entry payload — the equivalent of
 * Holochain's `AppEntryBytes`, which is what `check_entry_size` measures.
 *
 * Reference: sys_validate.rs check_entry_size -> ValidationOutcome::EntryTooLarge
 *
 * @throws Error if the entry exceeds MAX_ENTRY_SIZE
 */
export function checkEntrySize(entryContent: Uint8Array): void {
  if (entryContent.length > MAX_ENTRY_SIZE) {
    throw new Error(
      `EntryTooLarge: entry is ${entryContent.length} bytes, exceeds MAX_ENTRY_SIZE of ${MAX_ENTRY_SIZE}`
    );
  }
}

/**
 * Check that a link tag is within the size limit.
 *
 * Reference: sys_validate.rs check_tag_size -> ValidationOutcome::TagTooLarge
 *
 * @throws Error if the tag exceeds MAX_TAG_SIZE
 */
export function checkTagSize(tag: Uint8Array): void {
  if (tag.length > MAX_TAG_SIZE) {
    throw new Error(
      `TagTooLarge: link tag is ${tag.length} bytes, exceeds MAX_TAG_SIZE of ${MAX_TAG_SIZE}`
    );
  }
}

/**
 * Check that a new action's timestamp is not earlier than the previous action's.
 *
 * Host functions use `Date.now()`, which is monotonic in practice but unguarded —
 * a backward clock step would otherwise produce an action that real Holochain
 * sys-validation rejects. With no chain head (genesis path) there is nothing to
 * compare against.
 *
 * Reference: sys_validate.rs check_prev_timestamp -> PrevActionErrorKind::Timestamp
 *
 * @param timestampMicros - new action timestamp, microseconds
 * @param chainHead - current chain head, or null for a new chain
 * @throws Error if the new timestamp is earlier than the chain head timestamp
 */
export function checkPrevTimestamp(
  timestampMicros: number,
  chainHead: ChainHead | null
): void {
  if (!chainHead) return;
  const current = BigInt(timestampMicros);
  if (current < chainHead.timestamp) {
    throw new Error(
      `PrevActionError(Timestamp): new action timestamp ${current} is earlier than ` +
        `previous action timestamp ${chainHead.timestamp}`
    );
  }
}

// ============================================================================
// Checked invariants that depend on network-supplied data (Task 16)
// ============================================================================
//
// The checks below validate data HWC did not construct itself - an OpEntry
// received from elsewhere (recovery, must_get_agent_activity), a signature
// over an action whose signer isn't always the author, or a warrant. Unlike
// the by-construction invariants above, these can't be skipped.

/**
 * Result of a checked validation predicate below.
 */
export interface ValidationCheckResult {
  valid: boolean;
  reason?: string;
}

/**
 * The `EntryType` of the action's data, or `null` for actions with no entry
 * slot at all (everything except `Create`/`Update`).
 *
 * `Action.data` is typed via `@holochain/client`'s `ActionData` union, which
 * omits `Create`/`Update` entirely (the same client-js gap documented on
 * `isCreateAction`/`isUpdateAction` in `../types/holochain-types`), so this
 * reads through an `unknown` bounce once the type tag confirms the variant.
 * The `EntryType` import comes from `../types/holochain-serialization`
 * (the wire-shape ground truth using the real `"AgentPubKey"` tag), not
 * `@holochain/client`'s own `EntryType` (which mistags this variant
 * `"Agent"` - another client-js gap).
 */
function actionEntryType(action: Action): EntryType | null {
  const t = action.data.type as ActionType;
  if (t === ActionType.Create || t === ActionType.Update) {
    return (action.data as unknown as { entry_type: EntryType }).entry_type;
  }
  return null;
}

/**
 * The visibility of an `EntryType`.
 *
 * Ported from `EntryType::visibility` in
 * `holochain/crates/holochain_integrity_types/src/action.rs` (tag
 * `holochain-0.7.0-rc.5`).
 */
function entryTypeVisibility(entryType: EntryType): "Public" | "Private" {
  if (entryType === "AgentPubKey") return "Public";
  if (entryType === "CapClaim" || entryType === "CapGrant") return "Private";
  return entryType.App.visibility;
}

/**
 * Check that a `ChainOp`'s `OpEntry` slot is congruous with its action's
 * entry visibility.
 *
 * Ported faithfully from `check_entry_visibility` in
 * `holochain/crates/holochain/src/core/sys_validate.rs` (tag
 * `holochain-0.7.0-rc.5`). Ops whose variant carries no entry slot (no
 * `opEntry` field - `AgentActivity`, `DeleteEntry`, `DeleteRecord`,
 * `CreateLink`, `DeleteLink`) always pass. For entry-bearing ops:
 * - A `Public` entry-bearing op must carry its entry (`Present`) - except an
 *   `AgentPubKey` action, whose entry data is the entry hash already carried
 *   in the action, so `ActionOnly` is also valid.
 * - A `Private` entry-bearing op must withhold its entry (`Hidden` or
 *   `ActionOnly`). A `CreateEntry` op is the public entry-authority op, so a
 *   `Private` entry under it is ALWAYS a leak, regardless of whether the
 *   entry body itself is withheld - checked first, ahead of the general
 *   `Hidden`/`ActionOnly` cases, to match the Rust match arm order.
 */
export function checkEntryVisibility(op: ChainOp): ValidationCheckResult {
  const opEntry: OpEntry | null = "opEntry" in op ? op.opEntry : null;
  if (opEntry === null) return { valid: true };

  const action = op.signedAction.data;
  const entryType = actionEntryType(action);
  const visibility = entryType ? entryTypeVisibility(entryType) : null;

  if (visibility === "Public" && "Present" in opEntry) return { valid: true };

  if (visibility === "Private" && op.type === ChainOpType.CreateEntry) {
    return { valid: false, reason: "PrivateEntryLeaked" };
  }

  if (visibility === "Private" && "Hidden" in opEntry) return { valid: true };
  if (visibility === "Private" && "ActionOnly" in opEntry) return { valid: true };

  if (visibility === "Public" && "Hidden" in opEntry) {
    return { valid: false, reason: "OpEntry::Hidden is only for Private entry type" };
  }
  if (visibility === "Private" && "Present" in opEntry) {
    return { valid: false, reason: "PrivateEntryLeaked" };
  }
  if (visibility === "Public" && "ActionOnly" in opEntry) {
    if (entryType === "AgentPubKey") return { valid: true };
    return { valid: false, reason: "Op has public entry type but is missing its data" };
  }

  if (visibility === null && "ActionOnly" in opEntry) return { valid: true };
  if (visibility === null) {
    return { valid: false, reason: "Entry must be absent for action with no entry type" };
  }

  return { valid: false, reason: "Unhandled entry visibility case" };
}

/**
 * Verify the signature over an action.
 *
 * Ported from `verify_action_signature` in
 * `holochain/crates/holochain/src/core/sys_validate.rs` (tag
 * `holochain-0.7.0-rc.5`): signed by `actionSigner(action)`, which is almost
 * always `header.author`, except a `CloseChain` naming an agent migration
 * target (see `actionSigner`'s doc comment in `../signing/signing-provider`).
 *
 * `action` is cast to `SerializableAction` for `serializeAction` - the two
 * types are structurally identical (`{header, data}` with `data.type`
 * discriminating), so this is a safe direct cast, not a data transform (see
 * `../recovery/chain-recovery.ts`'s `verifyActionSignature` for the same
 * signature-verification logic applied to untrusted/possibly-flattened wire
 * data, which needs an actual normalization step first).
 */
export async function verifyActionSignature(
  action: Action,
  signature: Signature
): Promise<boolean> {
  await sodium.ready;
  const signerKey = actionSigner(action);
  const rawPubKey = sliceCore32(signerKey);
  const serialized = serializeAction(action as unknown as SerializableAction);
  return sodium.crypto_sign_verify_detached(signature, serialized, rawPubKey);
}

// ============================================================================
// Warrant checks
// ============================================================================
//
// HWC does not yet issue, gossip, or store warrants (no `WarrantOp`/warrant
// producer exists anywhere in this codebase - confirmed by grep). The type
// and check below are the minimal faithful port of the one warrant-shaped
// invariant Task 16 calls for (the reason-length cap); there is no
// warrant-equality/dedup call site to attach the "exclude reason" rule to
// yet (see the Task 16 report for this documented gap).

/**
 * Maximum byte length of a warrant's human-readable `reason`.
 *
 * Reference: `MAX_WARRANT_REASON_BYTES` in
 * `holochain/crates/holochain_zome_types/src/warrant.rs` (tag
 * `holochain-0.7.0-rc.5`).
 */
export const MAX_WARRANT_REASON_BYTES = 512;

/**
 * Minimal shape of a `ChainIntegrityWarrant::InvalidChainOp` sufficient for
 * the reason-length check. Ported from
 * `holochain/crates/holochain_zome_types/src/warrant.rs`; HWC has no other
 * warrant consumer yet, so the other fields (`action_author`, `action`,
 * `chain_op_type`) aren't modeled beyond what a future caller would need.
 */
export interface Warrant {
  reason: string;
}

/**
 * Check that a warrant's `reason` does not exceed `MAX_WARRANT_REASON_BYTES`.
 *
 * Ported from the `reason.len() > MAX_WARRANT_REASON_BYTES` check in
 * `validate_warrant_op`
 * (`holochain/crates/holochain/src/core/workflow/sys_validation_workflow.rs`,
 * tag `holochain-0.7.0-rc.5`). Rust's `String::len()` is a UTF-8 byte count,
 * so this measures encoded bytes rather than `reason.length` (UTF-16 code
 * units), matching multi-byte characters correctly.
 */
export function checkWarrant(warrant: Warrant): ValidationCheckResult {
  const bytes = new TextEncoder().encode(warrant.reason).length;
  if (bytes > MAX_WARRANT_REASON_BYTES) {
    return {
      valid: false,
      reason: `reason exceeds maximum length (${bytes} > ${MAX_WARRANT_REASON_BYTES} bytes)`,
    };
  }
  return { valid: true };
}
