/**
 * Validation Pipeline
 *
 * Implements inline validation for HWC:
 * - Converts pending records to Op types
 * - Resolves which integrity zome(s) to invoke for each Op
 * - Calls the `validate` WASM export on each integrity zome
 * - Aggregates results, throwing on Invalid or UnresolvedDependencies
 *
 * Reference: holochain/crates/holochain/src/core/workflow/call_zome_workflow.rs
 *   inline_validation() at lines 271-331
 * Reference: holochain/crates/holochain/src/core/workflow/app_validation_workflow.rs
 *   validate_op(), get_zomes_to_invoke() at lines 540-721
 */

import { encode } from "@msgpack/msgpack";
import { createLogger } from "./../../../shared/src/index.ts";

import type { CallContext, PendingRecord } from "./call-context.ts";
import type { DnaManifestRuntime, ZomeDefinition } from "../types/bundle-types.ts";
import type { Op } from "../dht/validation-op.ts";
import type { ValidateCallbackResult } from "../dht/validate-types.ts";
import { buildOpFromRecord, getOpVariant } from "../dht/validation-op.ts";
import type { CreateLinkResolver } from "../dht/validation-op.ts";
import { actionToOpTypes, ChainOpType } from "../dht/dht-op-types.ts";
import { buildRecord } from "../dht/record-converter.ts";
import { UnresolvedDependenciesError } from "./error.ts";
import { getRibosomeRuntime } from "./runtime.ts";
import { getHostFunctionRegistry } from "./host-fn/index.ts";
import {
  serializeToWasm,
  deserializeFromWasm,
} from "./serialization.ts";
import { getStorageProvider } from "../storage/storage-provider.ts";
import { Cascade, getNetworkCache, getNetworkService } from "../network/index.ts";
import { toHolochainAction } from "./host-fn/action-serialization.ts";
import type { StoredAction } from "../storage/types.ts";
import type { Action } from "../types/holochain-types.ts";
import {
  isCreateLinkAction,
  isDeleteAction,
  isDeleteLinkAction,
  isNewEntryAction,
} from "../types/holochain-types.ts";

const log = createLogger("Validate");

// ============================================================================
// Public API
// ============================================================================

/**
 * Run inline validation on pending records before committing.
 *
 * Matches Holochain's inline_validation flow:
 * 1. For each pending record
 * 2. For each op type from actionToOpTypes(action)
 * 3. Build the Op
 * 4. Determine which integrity zome(s) to invoke
 * 5. Call validate export on each zome
 * 6. If any returns Invalid, throw (caller should rollback)
 * 7. If any returns UnresolvedDependencies, throw (HWC can't retry)
 *
 * @param pendingRecords - Records created during this zome call
 * @param context - The current call context
 * @param dnaManifest - DNA manifest with integrity zome definitions
 * @throws Error if validation fails (Invalid or UnresolvedDependencies)
 */
export async function invokeInlineValidation(
  pendingRecords: PendingRecord[],
  context: CallContext,
  dnaManifest: DnaManifestRuntime
): Promise<void> {
  if (pendingRecords.length === 0) return;

  log.debug(
    `Running inline validation on ${pendingRecords.length} pending records`
  );

  const [dnaHash] = context.cellId;

  // Build a CreateLink resolver using Cascade for RegisterDeleteLink ops
  const createLinkResolver = buildCreateLinkResolver(dnaHash);

  for (const pendingRecord of pendingRecords) {
    const record = buildRecord(pendingRecord.action, pendingRecord.entry);
    const action = record.signed_action.hashed.content;
    const opTypes = actionToOpTypes(action);

    for (const opType of opTypes) {
      const op = buildOpFromRecord(record, opType, createLinkResolver);
      if (!op) {
        log.debug(
          ` Skipping op type ${opType} (could not build, e.g. missing CreateLink for DeleteLink)`
        );
        continue;
      }

      const variant = getOpVariant(op);
      log.debug(` Validating Op::${variant}`);

      // Determine which integrity zome(s) to invoke
      const zomes = getZomesToInvoke(op, dnaManifest, dnaHash);

      for (const zomeDef of zomes) {
        if (!zomeDef.wasm || zomeDef.wasm.length === 0) {
          log.debug(
            `  Skipping zome ${zomeDef.name} (no WASM available)`
          );
          continue;
        }

        const result = await callValidateExport(
          zomeDef,
          op,
          context,
          dnaHash
        );

        if (result === "Valid") {
          log.debug(`  ${zomeDef.name}: Valid`);
          continue;
        }

        if (typeof result === "object" && "Invalid" in result) {
          throw new Error(
            `Validation failed (${zomeDef.name}, Op::${variant}): ${result.Invalid}`
          );
        }

        if (
          typeof result === "object" &&
          "UnresolvedDependencies" in result
        ) {
          throw new Error(
            `Validation has unresolved dependencies (${zomeDef.name}, Op::${variant})`
          );
        }
      }
    }
  }

  log.debug("Inline validation passed for all records");
}

// ============================================================================
// Zome Resolution
// ============================================================================

/**
 * Determine which integrity zome(s) to invoke for validation of an Op.
 *
 * Follows Holochain's get_zomes_to_invoke logic from app_validation_workflow.rs.
 * Op variant names are 0.7's (see `../dht/validation-op.ts`'s header comment
 * for the rename from the pre-0.7 `Store*`/`Register*` names):
 *
 * | Op variant           | Zome resolution                                    |
 * |-----------------------|----------------------------------------------------|
 * | AgentActivity          | All integrity zomes                                |
 * | CreateRecord (App)     | integrity_zomes[action.entry_type.App.zome_index]  |
 * | CreateRecord (non-App) | All integrity zomes                                |
 * | CreateEntry (App)      | integrity_zomes[action.entry_type.App.zome_index]  |
 * | CreateEntry (non-App)  | All integrity zomes                                |
 * | Update (App)           | integrity_zomes[update.entry_type.App.zome_index]  |
 * | Update (non-App)       | All integrity zomes                                |
 * | Delete                 | Look up deleted action's entry type zome index     |
 * | CreateLink              | integrity_zomes[create_link.zome_index]            |
 * | DeleteLink              | integrity_zomes[create_link.zome_index]            |
 */
function getZomesToInvoke(
  op: Op,
  dnaManifest: DnaManifestRuntime,
  dnaHash: Uint8Array
): ZomeDefinition[] {
  const allIntegrity = dnaManifest.integrity_zomes;

  if ("AgentActivity" in op) {
    return allIntegrity;
  }

  if ("CreateRecord" in op) {
    const action = op.CreateRecord.record.signed_action.hashed.content;
    const zomeIndex = extractZomeIndexFromAction(action);
    if (zomeIndex !== null) {
      const zome = allIntegrity[zomeIndex];
      return zome ? [zome] : allIntegrity;
    }
    return allIntegrity;
  }

  if ("CreateEntry" in op) {
    const action = op.CreateEntry.action.hashed.content;
    const zomeIndex = extractZomeIndexFromAction(action);
    if (zomeIndex !== null) {
      const zome = allIntegrity[zomeIndex];
      return zome ? [zome] : allIntegrity;
    }
    return allIntegrity;
  }

  if ("Update" in op) {
    const update = op.Update.update.hashed.content;
    const zomeIndex = extractZomeIndexFromAction(update);
    if (zomeIndex !== null) {
      const zome = allIntegrity[zomeIndex];
      return zome ? [zome] : allIntegrity;
    }
    return allIntegrity;
  }

  if ("Delete" in op) {
    // Need to look up deleted action's entry type
    // For inline validation, the deleted action should be in local storage
    const deleteContent = op.Delete.delete.hashed.content;
    const deletesAddress = isDeleteAction(deleteContent)
      ? deleteContent.data.deletes_address
      : null;
    if (deletesAddress) {
      const storage = getStorageProvider();
      const deletedAction = storage.getAction(deletesAddress);
      if (deletedAction) {
        const zomeIndex = extractZomeIndexFromStoredAction(deletedAction);
        if (zomeIndex !== null) {
          const zome = allIntegrity[zomeIndex];
          return zome ? [zome] : allIntegrity;
        }
      }
    }
    return allIntegrity;
  }

  if ("CreateLink" in op) {
    const createLink = op.CreateLink.create_link.hashed.content;
    const zomeIndex = isCreateLinkAction(createLink) ? createLink.data.zome_index : null;
    if (typeof zomeIndex === "number") {
      const zome = allIntegrity[zomeIndex];
      return zome ? [zome] : allIntegrity;
    }
    return allIntegrity;
  }

  if ("DeleteLink" in op) {
    const createLink = op.DeleteLink.create_link;
    const zomeIndex = isCreateLinkAction(createLink) ? createLink.data.zome_index : null;
    if (typeof zomeIndex === "number") {
      const zome = allIntegrity[zomeIndex];
      return zome ? [zome] : allIntegrity;
    }
    return allIntegrity;
  }

  return allIntegrity;
}

/**
 * Extract zome_index from a nested (0.7 `{header, data}`) Action.
 * Returns the zome_index from `data.entry_type.App` (Create/Update),
 * `data.zome_index` (CreateLink), or by looking up the original action
 * (Delete/DeleteLink reference another action by hash).
 */
function extractZomeIndexFromAction(action: Action): number | null {
  if (isCreateLinkAction(action)) {
    return action.data.zome_index;
  }

  if (isDeleteAction(action) || isDeleteLinkAction(action)) {
    const address = isDeleteAction(action)
      ? action.data.deletes_address
      : action.data.link_add_address;
    const storage = getStorageProvider();
    const original = storage.getAction(address);
    return original ? extractZomeIndexFromStoredAction(original) : null;
  }

  if (isNewEntryAction(action)) {
    return extractZomeIndexFromEntryType(
      (action.data as unknown as { entry_type: unknown }).entry_type
    );
  }

  return null;
}

/**
 * Extract zome_index from an entry_type value.
 * entry_type can be: { App: { zome_index, entry_index, visibility } } | "AgentPubKey" | ...
 */
function extractZomeIndexFromEntryType(
  entryType: unknown
): number | null {
  if (!entryType || typeof entryType !== "object") return null;
  const et = entryType as Record<string, unknown>;
  if ("App" in et) {
    const app = et.App as Record<string, unknown>;
    if (typeof app.zome_index === "number") return app.zome_index;
  }
  return null;
}

/**
 * Extract zome_index from a StoredAction.
 */
function extractZomeIndexFromStoredAction(
  stored: unknown
): number | null {
  if (!stored || typeof stored !== "object") return null;
  const s = stored as Record<string, unknown>;

  // StoredAction has entryType as { entry_index, zome_id } for app entries
  if (s.actionType === "CreateLink" && typeof s.zomeIndex === "number") {
    return s.zomeIndex as number;
  }

  const entryType = s.entryType as Record<string, unknown> | undefined;
  if (entryType && typeof entryType.zome_id === "number") {
    return entryType.zome_id;
  }

  return null;
}

// ============================================================================
// WASM Validate Callback
// ============================================================================

/**
 * Call the `validate` WASM export on an integrity zome.
 *
 * Flow:
 * 1. Compile/cache the integrity zome's WASM module
 * 2. Create a validation-specific CallContext with isValidationContext = true
 * 3. Build import object with host functions
 * 4. Instantiate WASM module
 * 5. Check if `validate` export exists (if not, return "Valid")
 * 6. Serialize the Op with msgpack, pass to validate
 * 7. Deserialize and return the ValidateCallbackResult
 *
 * If the WASM throws (including UnresolvedDependenciesError from must_get_*),
 * it's caught and converted to UnresolvedDependencies or Invalid.
 */
async function callValidateExport(
  zomeDef: ZomeDefinition,
  op: Op,
  parentContext: CallContext,
  dnaHash: Uint8Array
): Promise<ValidateCallbackResult> {
  const runtime = getRibosomeRuntime();
  const registry = getHostFunctionRegistry();

  // Compile/cache the integrity zome WASM
  const wasmHash = new Uint8Array([
    ...dnaHash,
    ...new TextEncoder().encode(zomeDef.name),
  ]);
  const module = await runtime.getOrCompileModule(wasmHash, zomeDef.wasm!);

  // Create validation-specific context
  const validationContext: CallContext = {
    cellId: parentContext.cellId,
    zome: zomeDef.name,
    fn: "validate",
    payload: null,
    provenance: parentContext.provenance,
    dnaManifest: parentContext.dnaManifest,
    isValidationContext: true,
  };

  // Build import object with host functions
  const instanceRef = { current: null as WebAssembly.Instance | null };
  const imports = registry.buildImportObject(instanceRef, validationContext);

  // Instantiate WASM
  const instance = await runtime.instantiateModule(module, imports);
  instanceRef.current = instance;

  // Check if validate export exists
  const validateFn = instance.exports.validate as
    | ((ptr: number, len: number) => bigint)
    | undefined;

  if (!validateFn) {
    log.debug(`  ${zomeDef.name}: No validate export, returning Valid`);
    return "Valid";
  }

  try {
    // Serialize Op to WASM memory via ExternIO format.
    // The HDK's host_args::<ExternIO> expects binary-wrapped msgpack:
    //   1. encode(op) → opBytes (raw msgpack of Op)
    //   2. serializeToWasm(opBytes) → encode(Uint8Array) → binary-wrapped opBytes
    // The guest then: ExternIO.decode::<Op>() → rmp_serde::from_slice::<Op>(opBytes)
    const opBytes = new Uint8Array(encode(op));
    const { ptr: inputPtr, len: inputLen } = serializeToWasm(instance, opBytes);

    // Call validate
    const resultI64 = validateFn(inputPtr, inputLen);

    // Extract ptr and len from result
    const resultPtr = Number(resultI64 >> 32n);
    const resultLen = Number(resultI64 & 0xffffffffn);

    // Deserialize result
    const result = deserializeFromWasm(instance, resultPtr, resultLen);

    // Result is ExternResult<ValidateCallbackResult>
    // = { Ok: ValidateCallbackResult } | { Err: WasmError }
    if (result && typeof result === "object") {
      if ("Ok" in result) {
        let okValue = (result as any).Ok;
        // If Ok value is ExternIO (Uint8Array), decode it
        if (okValue instanceof Uint8Array) {
          const { decode } = await import("@msgpack/msgpack");
          okValue = decode(okValue);
        }
        return okValue as ValidateCallbackResult;
      }
      if ("Err" in result) {
        const errPayload = (result as any).Err;
        const errorMsg =
          errPayload?.Guest || errPayload?.message || JSON.stringify(errPayload);
        return { Invalid: `Validate callback error: ${errorMsg}` };
      }
    }

    // Unexpected result format
    log.debug(`  ${zomeDef.name}: Unexpected validate result:`, result);
    return "Valid";
  } catch (error) {
    // UnresolvedDependenciesError from must_get_* host functions
    if (
      error instanceof Error &&
      error.name === "UnresolvedDependenciesError"
    ) {
      const udError = error as UnresolvedDependenciesError;
      return { UnresolvedDependencies: udError.dependencies };
    }

    // Other WASM errors
    log.debug(
      `  ${zomeDef.name}: Validate callback threw:`,
      error
    );
    return {
      Invalid: `Validate callback threw: ${error instanceof Error ? error.message : String(error)}`,
    };
  }
}

// ============================================================================
// Helpers
// ============================================================================

/**
 * Build a CreateLink resolver that uses Cascade to fetch original CreateLink
 * actions for RegisterDeleteLink ops.
 */
function buildCreateLinkResolver(
  dnaHash: Uint8Array
): CreateLinkResolver {
  return (linkAddAddress) => {
    const storage = getStorageProvider();
    const cascade = new Cascade(
      storage,
      getNetworkCache(),
      getNetworkService()
    );
    const record = cascade.fetchRecord(dnaHash, linkAddAddress);
    if (!record) return null;

    const action = record.signed_action.hashed.content;
    // Convert to wire format if needed
    const localActionType = (action as unknown as StoredAction).actionType;
    let wireAction: Action;
    if (typeof localActionType === "string") {
      wireAction = toHolochainAction(action as unknown as StoredAction);
    } else {
      wireAction = action as unknown as Action;
    }

    // Verify it's a CreateLink. 0.7's DeleteLinkData.create_link carries the
    // full action (see ../dht/validation-op.ts's header comment), not a
    // stripped CreateLink struct - no more "strip the type field" step.
    if (!isCreateLinkAction(wireAction)) return null;
    return wireAction;
  };
}
