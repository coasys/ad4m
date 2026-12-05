/**
 * must_get_action host function
 *
 * Gets an action from the DHT. This is a network operation that MUST succeed.
 * Uses Cascade pattern: local storage → network cache → network.
 *
 * Input: MustGetActionInput (newtype wrapper around ActionHash - transparent in serde)
 * Output: SignedActionHashed = { hashed: { content: Action, hash: ActionHash }, signature: Signature }
 *
 * In validation context, throws UnresolvedDependenciesError if not found.
 * In normal context, throws a host function error.
 */

import type { HostFunctionImpl } from "./base.ts";
import { deserializeTypedFromWasm, serializeResult } from "../serialization.ts";
import { getStorageProvider } from "../../storage/storage-provider.ts";
import { Cascade, getNetworkCache, getNetworkService } from "../../network/index.ts";
import { UnresolvedDependenciesError } from "../error.ts";
import { toHolochainAction } from "./action-serialization.ts";
import type { StoredAction } from "../../storage/types.ts";
import { validateWasmHashInput } from "../wasm-io-types.ts";

/**
 * must_get_action host function implementation
 *
 * Retrieves a signed action by ActionHash using Cascade (local → cache → network).
 * Returns SignedActionHashed.
 */
export const mustGetAction: HostFunctionImpl = (
  context,
  inputPtr,
  inputLen
) => {
  const { callContext, instance } = context;
  const storage = getStorageProvider();
  const [dnaHash] = callContext.cellId;

  // Deserialize input - MustGetActionInput is a serde-transparent newtype
  const actionHash = deserializeTypedFromWasm(
    instance,
    inputPtr,
    inputLen,
    validateWasmHashInput,
    "MustGetActionInput (ActionHash)"
  );

  // Cascade lookup: local → cache → network
  const cascade = new Cascade(
    storage,
    getNetworkCache(),
    getNetworkService()
  );
  const record = cascade.fetchRecord(dnaHash, actionHash);

  if (!record) {
    if (callContext.isValidationContext) {
      throw new UnresolvedDependenciesError({ Hashes: [actionHash] });
    }
    throw new Error("must_get_action: Action not found");
  }

  // Convert action to Holochain wire format if from local storage
  const action = record.signed_action.hashed.content;
  const localActionType = (action as unknown as StoredAction).actionType;
  const wireAction =
    typeof localActionType === "string"
      ? toHolochainAction(action as unknown as StoredAction)
      : action;

  // Return SignedActionHashed = { hashed: { content, hash }, signature }
  const signedActionHashed = {
    hashed: {
      content: wireAction,
      hash: record.signed_action.hashed.hash,
    },
    signature: record.signed_action.signature,
  };

  return serializeResult(instance, signedActionHashed);
};
