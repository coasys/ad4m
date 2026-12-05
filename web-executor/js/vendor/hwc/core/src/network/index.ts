/**
 * Network Module
 *
 * Provides network data retrieval functionality for HWC.
 * Implements a cascade pattern: local storage → network cache → network.
 */

import type { NetworkService } from './types.ts';

// Types
export type {
  NetworkService,
  AsyncNetworkService,
  NetworkRecord,
  NetworkLink,
  NetworkEntry,
  NetworkFetchOptions,
  CacheEntry,
  NetworkCacheOptions,
  AgentActivityResponse,
  MustGetAgentActivityResponse,
  RegisterAgentActivity,
  ChainStatus,
  ChainItems,
  HighestObserved,
} from './types.ts';

// Errors
export { NetworkError, isNetworkError } from './types.ts';

// Cache
export { NetworkCache, getNetworkCache, resetNetworkCache } from './cache.ts';

// Services
export { MockNetworkService } from './mock-service.ts';
export { WebSocketNetworkService, getWebSocketService, initWebSocketService } from './websocket-service.ts';
export type { ClientMessage, ServerMessage, ConnectionState, SignalCallback, StateCallback, WebSocketServiceOptions } from './websocket-service.ts';

// Cascade
export { Cascade } from './cascade.ts';
export type { CascadeOptions } from './cascade.ts';

// GetStrategy mode: controls whether happ-provided GetStrategy is honored or forced to Network
export type GetStrategyMode = 'compatibility' | 'honor';
let getStrategyMode: GetStrategyMode = 'compatibility';

// NetworkError mode: controls whether server errors (HTTP 5xx) are propagated to the zome
// - 'swallow' (default): errors are caught and logged, null/empty returned (legacy behavior)
// - 'propagate': errors bubble up as WasmError::Host to the zome (matches real conductor)
export type NetworkErrorMode = 'swallow' | 'propagate';
let networkErrorMode: NetworkErrorMode = 'swallow';

/**
 * Set the GetStrategy mode.
 * - 'compatibility' (default): forces all get/get_links to Network strategy,
 *   ignoring what the happ requests. Safe for happs not designed for zero-arc.
 * - 'honor': respects the happ's GetStrategy, enabling Local-first caching.
 */
export function setGetStrategyMode(mode: GetStrategyMode): void {
  getStrategyMode = mode;
}

export function getGetStrategyMode(): GetStrategyMode {
  return getStrategyMode;
}

export function resetGetStrategyMode(): void {
  getStrategyMode = 'compatibility';
}

export function setNetworkErrorMode(mode: NetworkErrorMode): void {
  networkErrorMode = mode;
}

export function getNetworkErrorMode(): NetworkErrorMode {
  return networkErrorMode;
}

export function resetNetworkErrorMode(): void {
  networkErrorMode = 'swallow';
}

// Global network service configuration
let globalNetworkService: NetworkService | null = null;

/**
 * Set the global network service for cascade lookups
 * Use this to inject MockNetworkService for testing
 */
export function setNetworkService(service: NetworkService | null): void {
  globalNetworkService = service;
}

/**
 * Get the current global network service
 */
export function getNetworkService(): NetworkService | null {
  return globalNetworkService;
}

/**
 * Reset network service to null (for testing)
 */
export function resetNetworkService(): void {
  globalNetworkService = null;
}
