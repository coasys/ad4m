/**
 * Host Function Registry
 *
 * Manages registration and import of Holochain host functions.
 */

import type { CallContext } from "../call-context.ts";
import { wrapHostFunction } from "./base.ts";
import type { HostFunctionImpl } from "./base.ts";
import { createLogger } from "./../../../../shared/src/index.ts";

const log = createLogger('HostFn');

// Import all host functions
import { call as callImpl } from "./call.ts";
import { agentInfo } from "./agent_info.ts";
import { dnaInfo, dnaInfoV2 } from "./dna_info.ts";
import { zomeInfo } from "./zome_info.ts";
import { callInfo } from "./call_info.ts";
import { randomBytes } from "./random_bytes.ts";
import { sysTime } from "./sys_time.ts";
import { trace } from "./trace.ts";
import { hash } from "./hash.ts";
import { sign } from "./sign.ts";
import { signEphemeral } from "./sign_ephemeral.ts";
import { verifySignature } from "./verify_signature.ts";
import { create } from "./create.ts";
import { get } from "./get.ts";
import { update } from "./update.ts";
import { deleteEntry } from "./delete.ts";
import { query } from "./query.ts";
import { createLink } from "./create_link.ts";
import { getLinks } from "./get_links.ts";
import { deleteLink } from "./delete_link.ts";
import { countLinks } from "./count_links.ts";
import { mustGetEntry } from "./must_get_entry.ts";
import { mustGetAction } from "./must_get_action.ts";
import { mustGetValidRecord } from "./must_get_valid_record.ts";
import { mustGetAgentActivity } from "./must_get_agent_activity.ts";
import { getAgentActivity } from "./get_agent_activity.ts";
import { getInitProperties } from "./get_init_properties.ts";
import { allocate } from "./allocate.ts";
import { deallocate } from "./deallocate.ts";
import { emit_signal } from "./emit_signal.ts";
import { getDetails } from "./get_details.ts";
import { getLinksDetails } from "./get_links_details.ts";
import { sendRemoteSignal } from "./send_remote_signal.ts";
import * as stubs from "./stubs.ts";

/**
 * Registry for host functions
 *
 * Manages the collection of available host functions and builds
 * the import object for WASM instantiation.
 */
export class HostFunctionRegistry {
  private functions = new Map<string, HostFunctionImpl>();

  /**
   * Register a host function
   *
   * @param name - Host function name (e.g., "__hc__agent_info_1")
   * @param impl - Host function implementation
   */
  registerHostFunction(name: string, impl: HostFunctionImpl): void {
    log.debug(` Registering host function: ${name}`);
    this.functions.set(name, impl);
  }

  /**
   * Build WASM import object for a specific call context
   *
   * Creates the import object with all registered host functions bound
   * to the current call context and WASM instance.
   *
   * @param instance - WASM instance (needed for memory access in host functions)
   * @param context - Current zome call context
   * @returns Import object for WebAssembly.instantiate
   */
  buildImportObject(
    instanceRef: { current: WebAssembly.Instance | null },
    context: CallContext
  ): WebAssembly.Imports {
    const env: Record<string, (ptr: number, len: number) => bigint> = {};

    for (const [name, impl] of this.functions.entries()) {
      const wrapped = wrapHostFunction(name, impl);
      env[name] = wrapped(instanceRef, context);
    }

    return { env };
  }

  /**
   * Get the number of registered host functions
   */
  get size(): number {
    return this.functions.size;
  }

  /**
   * Check if a host function is registered
   */
  has(name: string): boolean {
    return this.functions.has(name);
  }

  /**
   * Get all registered host function names
   */
  getNames(): string[] {
    return Array.from(this.functions.keys());
  }
}

/**
 * Global host function registry singleton
 */
let globalRegistry: HostFunctionRegistry | null = null;

/**
 * Initialize host function registry with all available host functions
 */
function initializeRegistry(): HostFunctionRegistry {
  const registry = new HostFunctionRegistry();

  // Register info host functions
  registry.registerHostFunction("__hc__agent_info_1", agentInfo);
  registry.registerHostFunction("__hc__dna_info_1", dnaInfo);
  registry.registerHostFunction("__hc__zome_info_1", zomeInfo);
  registry.registerHostFunction("__hc__call_info_1", callInfo);

  // Register utility host functions
  registry.registerHostFunction("__hc__random_bytes_1", randomBytes);
  registry.registerHostFunction("__hc__sys_time_1", sysTime);
  registry.registerHostFunction("__hc__trace_1", trace);
  registry.registerHostFunction("__hc__hash_1", hash);

  // Register memory management host functions
  registry.registerHostFunction("__hc__allocate_1", allocate);
  registry.registerHostFunction("__hc__deallocate_1", deallocate);

  // Register signing host functions
  registry.registerHostFunction("__hc__sign_1", sign);
  registry.registerHostFunction("__hc__sign_ephemeral_1", signEphemeral);
  registry.registerHostFunction("__hc__verify_signature_1", verifySignature);

  // Register CRUD host functions
  registry.registerHostFunction("__hc__create_1", create);
  registry.registerHostFunction("__hc__get_1", get);
  registry.registerHostFunction("__hc__update_1", update);
  registry.registerHostFunction("__hc__delete_1", deleteEntry);
  registry.registerHostFunction("__hc__query_1", query);

  // Register link host functions
  registry.registerHostFunction("__hc__create_link_1", createLink);
  registry.registerHostFunction("__hc__get_links_1", getLinks);
  registry.registerHostFunction("__hc__delete_link_1", deleteLink);
  registry.registerHostFunction("__hc__count_links_1", countLinks);

  // Register must_get_* host functions (Cascade-based implementations)
  registry.registerHostFunction("__hc__must_get_entry_1", mustGetEntry);
  registry.registerHostFunction("__hc__must_get_action_1", mustGetAction);
  registry.registerHostFunction(
    "__hc__must_get_valid_record_1",
    mustGetValidRecord
  );

  // Register all other stub host functions (Priority 2+)
  // DHT / Agent Activity
  registry.registerHostFunction(
    "__hc__get_agent_activity_1",
    getAgentActivity
  );
  registry.registerHostFunction(
    "__hc__must_get_agent_activity_1",
    mustGetAgentActivity
  );
  registry.registerHostFunction("__hc__get_details_1", getDetails);
  registry.registerHostFunction(
    "__hc__get_links_details_1",
    getLinksDetails
  );
  registry.registerHostFunction(
    "__hc__get_validation_receipts_1",
    stubs.getValidationReceipts
  );

  // Cross-zome/cell calls
  registry.registerHostFunction("__hc__call_1", callImpl);

  // Signals
  registry.registerHostFunction("__hc__emit_signal_1", emit_signal);
  registry.registerHostFunction("__hc__send_remote_signal_1", sendRemoteSignal);

  // Capabilities
  registry.registerHostFunction("__hc__capability_info_1", stubs.capabilityInfo);
  registry.registerHostFunction(
    "__hc__capability_claims_1",
    stubs.capabilityClaims
  );
  registry.registerHostFunction(
    "__hc__capability_grants_1",
    stubs.capabilityGrants
  );

  // Clone cells
  registry.registerHostFunction(
    "__hc__create_clone_cell_1",
    stubs.createCloneCell
  );
  registry.registerHostFunction(
    "__hc__delete_clone_cell_1",
    stubs.deleteCloneCell
  );
  registry.registerHostFunction(
    "__hc__enable_clone_cell_1",
    stubs.enableCloneCell
  );
  registry.registerHostFunction(
    "__hc__disable_clone_cell_1",
    stubs.disableCloneCell
  );

  // Chain management
  registry.registerHostFunction("__hc__close_chain_1", stubs.closeChain);
  registry.registerHostFunction("__hc__open_chain_1", stubs.openChain);

  // Migration (0.7): init-time access to install-time RoleSettings.init_properties
  registry.registerHostFunction(
    "__hc__get_init_properties_1",
    getInitProperties
  );

  // Scheduling
  registry.registerHostFunction("__hc__schedule_1", stubs.schedule);
  registry.registerHostFunction("__hc__sleep_1", stubs.sleep);

  // Countersigning
  registry.registerHostFunction(
    "__hc__accept_countersigning_preflight_request_1",
    stubs.acceptCountersigningPreflightRequest
  );

  // X25519 encryption
  registry.registerHostFunction(
    "__hc__create_x25519_keypair_1",
    stubs.createX25519Keypair
  );
  registry.registerHostFunction(
    "__hc__x_25519_x_salsa20_poly1305_encrypt_1",
    stubs.x25519XSalsa20Poly1305Encrypt
  );
  registry.registerHostFunction(
    "__hc__x_25519_x_salsa20_poly1305_decrypt_1",
    stubs.x25519XSalsa20Poly1305Decrypt
  );

  // Ed25519 + XSalsa20Poly1305 encryption
  registry.registerHostFunction(
    "__hc__ed_25519_x_salsa20_poly1305_encrypt_1",
    stubs.ed25519XSalsa20Poly1305Encrypt
  );
  registry.registerHostFunction(
    "__hc__ed_25519_x_salsa20_poly1305_decrypt_1",
    stubs.ed25519XSalsa20Poly1305Decrypt
  );

  // XSalsa20Poly1305 shared secret encryption
  registry.registerHostFunction(
    "__hc__x_salsa20_poly1305_encrypt_1",
    stubs.xSalsa20Poly1305Encrypt
  );
  registry.registerHostFunction(
    "__hc__x_salsa20_poly1305_decrypt_1",
    stubs.xSalsa20Poly1305Decrypt
  );
  registry.registerHostFunction(
    "__hc__x_salsa20_poly1305_shared_secret_create_random_1",
    stubs.xSalsa20Poly1305SharedSecretCreateRandom
  );
  registry.registerHostFunction(
    "__hc__x_salsa20_poly1305_shared_secret_export_1",
    stubs.xSalsa20Poly1305SharedSecretExport
  );
  registry.registerHostFunction(
    "__hc__x_salsa20_poly1305_shared_secret_ingest_1",
    stubs.xSalsa20Poly1305SharedSecretIngest
  );

  // DNA info version 2 (HDI 0.7+ uses this instead of v1)
  registry.registerHostFunction("__hc__dna_info_2", dnaInfoV2);

  log.debug(`Initialized registry with ${registry.size} host functions`);

  return registry;
}

/**
 * Get or create the global host function registry
 *
 * @returns Global host function registry instance
 */
export function getHostFunctionRegistry(): HostFunctionRegistry {
  if (!globalRegistry) {
    globalRegistry = initializeRegistry();
  }
  return globalRegistry;
}
