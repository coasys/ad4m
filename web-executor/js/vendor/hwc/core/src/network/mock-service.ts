/**
 * Mock Network Service
 *
 * A mock implementation of NetworkService for testing purposes.
 * Allows pre-configuring responses for specific hashes.
 */

import type {
  NetworkService,
  NetworkRecord,
  NetworkLink,
  NetworkFetchOptions,
  AgentActivityResponse,
  MustGetAgentActivityResponse,
} from './types.ts';
import type { DnaHash, AnyDhtHash, AgentPubKey, ActionHash } from '../types/holochain-types.ts';
import { encodeHashToBase64 } from '../types/holochain-types.ts';

/**
 * Mock network service for testing
 *
 * Usage:
 * ```typescript
 * const mockNetwork = new MockNetworkService();
 * mockNetwork.addRecord(hash, record);
 * mockNetwork.addLinks(baseAddress, links);
 *
 * // In tests:
 * const result = mockNetwork.getRecordSync(dnaHash, hash);
 * expect(result).toEqual(record);
 * ```
 */
export class MockNetworkService implements NetworkService {
  private records = new Map<string, NetworkRecord>();
  private links = new Map<string, NetworkLink[]>();
  private details = new Map<string, any>();
  private available = true;
  private callLog: Array<{ method: string; args: any[] }> = [];

  /**
   * Add a record that will be returned for the given hash
   */
  addRecord(hash: AnyDhtHash, record: NetworkRecord): void {
    const key = encodeHashToBase64(hash);
    this.records.set(key, record);
  }

  /**
   * Add links that will be returned for the given base address
   */
  addLinks(baseAddress: AnyDhtHash, links: NetworkLink[]): void {
    const key = encodeHashToBase64(baseAddress);
    const existing = this.links.get(key) || [];
    this.links.set(key, [...existing, ...links]);
  }

  /**
   * Add details that will be returned for the given hash
   */
  addDetails(hash: AnyDhtHash, details: any): void {
    const key = encodeHashToBase64(hash);
    this.details.set(key, details);
  }

  /**
   * Clear all mock data
   */
  clear(): void {
    this.records.clear();
    this.links.clear();
    this.details.clear();
    this.callLog = [];
  }

  /**
   * Set whether the network is available
   */
  setAvailable(available: boolean): void {
    this.available = available;
  }

  /**
   * Get the call log for verification in tests
   */
  getCallLog(): Array<{ method: string; args: any[] }> {
    return [...this.callLog];
  }

  /**
   * Clear the call log
   */
  clearCallLog(): void {
    this.callLog = [];
  }

  // NetworkService implementation

  getRecordSync(
    dnaHash: DnaHash,
    hash: AnyDhtHash,
    options?: NetworkFetchOptions
  ): NetworkRecord | null {
    this.callLog.push({
      method: 'getRecordSync',
      args: [dnaHash, hash, options],
    });

    if (!this.available) {
      throw new Error('Network unavailable');
    }

    const key = encodeHashToBase64(hash);
    return this.records.get(key) || null;
  }

  getLinksSync(
    dnaHash: DnaHash,
    baseAddress: AnyDhtHash,
    linkType?: number,
    zomeIndex?: number,
    options?: NetworkFetchOptions
  ): NetworkLink[] {
    this.callLog.push({
      method: 'getLinksSync',
      args: [dnaHash, baseAddress, linkType, zomeIndex, options],
    });

    if (!this.available) {
      throw new Error('Network unavailable');
    }

    const key = encodeHashToBase64(baseAddress);
    let links = this.links.get(key) || [];

    // Filter by link type if specified
    if (linkType !== undefined) {
      links = links.filter((l) => l.link_type === linkType);
    }

    return links;
  }

  getDetailsSync(
    dnaHash: DnaHash,
    hash: AnyDhtHash,
    options?: NetworkFetchOptions
  ): any | null {
    this.callLog.push({
      method: 'getDetailsSync',
      args: [dnaHash, hash, options],
    });

    if (!this.available) {
      throw new Error('Network unavailable');
    }

    const key = encodeHashToBase64(hash);
    return this.details.get(key) ?? null;
  }

  countLinksSync(
    dnaHash: DnaHash,
    baseAddress: AnyDhtHash,
    linkType?: number,
    zomeIndex?: number,
    options?: NetworkFetchOptions
  ): number {
    this.callLog.push({
      method: 'countLinksSync',
      args: [dnaHash, baseAddress, linkType, zomeIndex, options],
    });

    if (!this.available) {
      throw new Error('Network unavailable');
    }

    const key = encodeHashToBase64(baseAddress);
    let links = this.links.get(key) || [];

    if (linkType !== undefined) {
      links = links.filter((l) => l.link_type === linkType);
    }

    return links.length;
  }

  getAgentActivitySync(
    dnaHash: DnaHash,
    agentPubKey: AgentPubKey,
    activityRequest: 'status' | 'full',
    options?: NetworkFetchOptions
  ): AgentActivityResponse | null {
    this.callLog.push({
      method: 'getAgentActivitySync',
      args: [dnaHash, agentPubKey, activityRequest, options],
    });

    if (!this.available) {
      throw new Error('Network unavailable');
    }

    return null;
  }

  mustGetAgentActivitySync(
    dnaHash: DnaHash,
    agent: AgentPubKey,
    chainTop: ActionHash,
    includeCachedEntries: boolean,
    options?: NetworkFetchOptions
  ): MustGetAgentActivityResponse | null {
    this.callLog.push({
      method: 'mustGetAgentActivitySync',
      args: [dnaHash, agent, chainTop, includeCachedEntries, options],
    });

    if (!this.available) {
      throw new Error('Network unavailable');
    }

    return null;
  }

  isAvailable(): boolean {
    return this.available;
  }

  getLinkerUrl(): string | null {
    return 'mock://test-linker';
  }
}
