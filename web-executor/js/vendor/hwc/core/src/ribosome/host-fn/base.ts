/**
 * Host Function Base Types
 *
 * Core types and utilities for implementing Holochain host functions.
 */

import type { CallContext } from "../call-context.ts";
import { HostFnError, hostFunctionError } from "../error.ts";
import { isNetworkError } from "../../network/types.ts";
import { getNetworkErrorMode } from "../../network/index.ts";
import { serializeErrorResult } from "../serialization.ts";
import { recordHostFunction } from "../perf.ts";

/**
 * Context available to host functions during execution
 */
export interface HostFunctionContext {
  /** Current zome call context */
  callContext: CallContext;

  /** WASM instance being executed */
  instance: WebAssembly.Instance;
}

/**
 * Host function implementation signature
 *
 * All host functions follow this pattern:
 * - Receive pointer and length of serialized input (MessagePack)
 * - Return i64 with ptr in high 32 bits, len in low 32 bits
 * - Can be synchronous or asynchronous
 *   - Async host functions are NOT truly supported by WASM spec
 *   - Workaround: We'll handle async by making zome execution itself async
 *   - Storage reads/writes use IndexedDB (async), so host functions must support await
 */
export type HostFunctionImpl = (
  context: HostFunctionContext,
  inputPtr: number,
  inputLen: number
) => bigint | Promise<bigint>;

/**
 * Wrap a host function with error handling
 *
 * This uses a mutable instance reference that gets updated after WASM instantiation.
 * This allows host functions to access the real WASM instance memory instead of
 * a placeholder instance used during import object creation.
 *
 * @param name - Host function name for error reporting
 * @param impl - Host function implementation
 * @returns Wrapped function with error handling
 */
export function wrapHostFunction(
  name: string,
  impl: HostFunctionImpl
): (
  instanceRef: { current: WebAssembly.Instance | null },
  context: CallContext
) => (ptr: number, len: number) => bigint {
  return (instanceRef: { current: WebAssembly.Instance | null }, context: CallContext) => {
    return (inputPtr: number, inputLen: number): bigint => {
      const start = performance.now();
      try {
        // Extract actual instance from reference
        if (!instanceRef.current) {
          throw new Error(`Host function ${name} called before WASM instantiation`);
        }

        const hostContext: HostFunctionContext = {
          callContext: context,
          instance: instanceRef.current,
        };
        const result = impl(hostContext, inputPtr, inputLen);

        // If result is a Promise, we can't handle it synchronously from WASM
        // This should not happen in Step 6 with our session cache pattern
        if (result instanceof Promise) {
          throw new Error(
            `Host function ${name} returned Promise - async not supported in WASM context ` +
            `(Step 7+ will add proper async support)`
          );
        }

        return result;
      } catch (error) {
        // HostFnError: serialize as Result::Err(WasmError::Host) back to guest
        if (error instanceof HostFnError) {
          if (!instanceRef.current) {
            throw new Error(`Cannot serialize error: no WASM instance`);
          }
          return serializeErrorResult(instanceRef.current, error.hostMessage);
        }
        // NetworkError from cascade/network: serialize as WasmError::Host
        // This matches the real conductor which propagates CascadeError::NetworkError
        // as WasmError { error: Host("message") } to the zome.
        // Defense-in-depth: the cascade also checks the mode before re-throwing,
        // but a host function could call network directly without going through cascade.
        if (isNetworkError(error) && getNetworkErrorMode() === 'propagate') {
          if (!instanceRef.current) {
            throw new Error(`Cannot serialize error: no WASM instance`);
          }
          return serializeErrorResult(instanceRef.current, `Network error: ${error.message}`);
        }
        // Re-throw RibosomeErrors as-is
        if (error instanceof Error && error.name === "RibosomeError") {
          throw error;
        }
        // Re-throw UnresolvedDependenciesError for validation short-circuit
        if (error instanceof Error && error.name === "UnresolvedDependenciesError") {
          throw error;
        }
        // Wrap other errors, including the cause message for debuggability
        const causeMsg = error instanceof Error ? error.message : String(error);
        throw hostFunctionError(`${name}: ${causeMsg}`, error);
      } finally {
        recordHostFunction(name, performance.now() - start);
      }
    };
  };
}
