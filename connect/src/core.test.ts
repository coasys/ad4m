import { describe, it, expect, beforeEach, vi, afterEach } from 'vitest';
import Ad4mConnect from './core';
import { setLocal, getLocal } from './utils';
import { AgentStatus, Ad4mClient, RpcError } from '@coasys/ad4m';

// The version every key is stored under, pinned so the tests can name earlier ones.
vi.mock('../../package.json', () => ({ version: '0.10.2-staging.3' }));

const { mockAgent, mockRuntime, mockClientInstance, hosting } = vi.hoisted(() => {
  const mockAgent = {
    isLocked: vi.fn().mockResolvedValue(false),
    status: vi.fn(),
    requestCapability: vi.fn().mockResolvedValue('req-123'),
    generateJwt: vi.fn().mockResolvedValue('jwt-token'),
    hostingUserInfo: (): unknown => undefined,
    requestLoginVerification: vi.fn().mockResolvedValue({ success: true, message: 'Sent', requiresPassword: false, isExistingUser: true }),
    verifyEmailCode: vi.fn().mockResolvedValue('jwt-from-email'),
    loginUser: vi.fn().mockResolvedValue('jwt-from-login'),
    createUser: vi.fn().mockResolvedValue({ success: true }),
    signMessage: vi.fn().mockResolvedValue({ signature: 'sig', publicKey: 'pk' }),
    computeLog: vi.fn().mockResolvedValue([]),
    requestPayment: vi.fn().mockResolvedValue({ success: true, amountHOT: '100' }),
  };

  /**
   * The client's `hosting.info` entry as the mirror keeps it: a subscriber to an entry that is not
   * fresh makes it read once through `hosting.request`, and `push` is an event.
   */
  const hosting = {
    request: vi.fn().mockResolvedValue({
      email: 'test@test.com',
      remainingCredits: '100',
      hotWalletAddress: '0x123',
      freeAccess: false,
    }),
    snapshot: { state: 'unknown', value: undefined as unknown, error: undefined, initial: true },
    listeners: new Set<(s: unknown) => void>(),
    reset() {
      this.snapshot = { state: 'unknown', value: undefined, error: undefined, initial: true };
      this.listeners.clear();
    },
    push(value: unknown) {
      this.snapshot = { state: 'fresh', value, error: undefined, initial: false };
      this.listeners.forEach((fn) => fn(this.snapshot));
    },
    /** The request failed: the entry is in `error` and its subscribers are told. */
    fail(error: unknown) {
      this.snapshot = { state: 'error', value: undefined, error, initial: false };
      this.listeners.forEach((fn) => fn(this.snapshot));
    },
    /** Awaiting an entry that is not fresh sends one request. */
    then(onfulfilled?: (value: unknown) => unknown, onrejected?: (error: unknown) => unknown) {
      this.snapshot = { ...this.snapshot, state: 'loading' };
      return this.request()
        .then((value: unknown) => { this.push(value); return value; })
        .then(onfulfilled, onrejected);
    },
    getSnapshot() { return this.snapshot; },
    subscribe(fn: (s: unknown) => void) {
      this.listeners.add(fn);
      if (this.snapshot.state === 'unknown') {
        this.snapshot = { ...this.snapshot, state: 'loading' };
        this.request().then((value: unknown) => this.push(value));
      }
      return () => { this.listeners.delete(fn); };
    },
  };
  mockAgent.hostingUserInfo = () => hosting;

  const mockRuntime = {
    info: vi.fn().mockResolvedValue({}),
    multiUserEnabled: vi.fn().mockResolvedValue(true),
  };

  const mockClientInstance = {
    close: vi.fn(),
    on: vi.fn(),
    onAuthFailed: vi.fn(),
    agent: mockAgent,
    runtime: mockRuntime,
  };

  return { mockAgent, mockRuntime, mockClientInstance, hosting };
});

// Mock @coasys/ad4m
vi.mock('@coasys/ad4m', async (importOriginal) => ({
  ...(await importOriginal() as any),
  Ad4mClient: vi.fn().mockImplementation(() => mockClientInstance),
}));

/** What \`agent.status\` resolves to: built by the real AgentStatus, which turns a missing flag into false. */
const agentStatus = (obj: object) => new AgentStatus(obj);

// Mock only checkConnection and isEmbedded from utils (keep the real localStorage helpers)
vi.mock('./utils', async (importOriginal) => {
  const actual = await importOriginal() as any;
  return {
    ...actual,
    checkConnection: vi.fn().mockResolvedValue(undefined),
    isEmbedded: vi.fn().mockReturnValue(false),
  };
});

const defaultOptions = {
  appInfo: {
    name: 'Test App',
    description: 'A test application',
    url: 'http://localhost:3000',
    iconPath: '/icon.png',
  },
  capabilities: [{ with: { domain: '*', pointers: ['*'] }, can: ['*'] }],
};

describe('Ad4mConnect', () => {
  beforeEach(() => {
    localStorage.clear();
    // Reset call counts without clearing implementations
    mockAgent.isLocked.mockClear();
    mockAgent.status.mockClear();
    mockAgent.requestCapability.mockClear();
    mockAgent.generateJwt.mockClear();
    hosting.request.mockClear();
    hosting.reset();
    mockAgent.requestLoginVerification.mockClear();
    mockAgent.verifyEmailCode.mockClear();
    mockAgent.loginUser.mockClear();
    mockAgent.createUser.mockClear();
    mockClientInstance.close.mockClear();
    mockClientInstance.onAuthFailed.mockClear();
    (Ad4mClient as any).mockClear();
    mockRuntime.info.mockClear();
    mockRuntime.multiUserEnabled.mockClear();
    // Restore default implementations
    mockAgent.isLocked.mockResolvedValue(false);
    mockAgent.status.mockResolvedValue(agentStatus({ isInitialized: true, isUnlocked: true }));
  });

  describe('constructor', () => {
    it('creates instance with default port and url', () => {
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.port).toBe(12000);
      expect(conn.url).toBe('http://localhost:12000');
      expect(conn.token).toBe('');
      expect(conn.connectionState).toBe('not-connected');
      expect(conn.authState).toBe('unauthenticated');
    });

    it('uses provided port and url from options', () => {
      const conn = new Ad4mConnect({ ...defaultOptions, port: 5000, url: 'http://myhost:5000' });
      expect(conn.port).toBe(5000);
      expect(conn.url).toBe('http://myhost:5000');
    });

    it('restores token from localStorage', () => {
      setLocal('ad4m-token', 'saved-jwt');
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.token).toBe('saved-jwt');
    });

    it('restores the session an earlier version stored, so an upgrade does not log the user out', () => {
      localStorage.setItem('0.10.2-staging.2/ad4m-token', 'old-version-jwt');
      localStorage.setItem('0.10.2-staging.2/ad4m-url', 'https://node.example:12000');
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.token).toBe('old-version-jwt');
      expect(conn.url).toBe('https://node.example:12000');
      expect(getLocal('ad4m-token')).toBe('old-version-jwt');
    });

    it('restores no session an earlier minor version stored: a minor upgrade starts logged out', () => {
      localStorage.setItem('0.9.4/ad4m-token', 'old-minor-jwt');
      localStorage.setItem('0.9.4/ad4m-url', 'https://node.example:12000');
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.token).toBe('');
      expect(getLocal('ad4m-token')).toBeNull();
    });

    it('restores no earlier session stored for another executor than the app names', () => {
      localStorage.setItem('0.10.2-staging.2/ad4m-token', 'old-executor-jwt');
      localStorage.setItem('0.10.2-staging.2/ad4m-url', 'https://old-node.example:12000');
      const conn = new Ad4mConnect({ ...defaultOptions, url: 'https://new-node.example:12000' });
      expect(conn.token).toBe('');
      expect(conn.url).toBe('https://new-node.example:12000');
      expect(getLocal('ad4m-token')).toBeNull();
    });

    it('restores an earlier session stored for the executor the app names', () => {
      localStorage.setItem('0.10.2-staging.2/ad4m-token', 'same-executor-jwt');
      localStorage.setItem('0.10.2-staging.2/ad4m-url', 'https://node.example:12000');
      const conn = new Ad4mConnect({ ...defaultOptions, url: 'https://node.example:12000' });
      expect(conn.token).toBe('same-executor-jwt');
    });

    it('restores URL from localStorage', () => {
      setLocal('ad4m-url', 'http://saved:9999');
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.url).toBe('http://saved:9999');
    });

    it('defaults hostIndexUrl to hosting.ad4m.dev', () => {
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.hostIndexUrl).toBe('https://hosting.ad4m.dev');
    });

    it('uses custom hostIndexUrl from options', () => {
      const conn = new Ad4mConnect({ ...defaultOptions, hostIndexUrl: 'https://custom.index' });
      expect(conn.hostIndexUrl).toBe('https://custom.index');
    });
  });

  describe('baseUrl', () => {
    it('normalizes ws:// to http://', () => {
      const conn = new Ad4mConnect({ ...defaultOptions, url: 'ws://localhost:12000' });
      expect(conn.baseUrl).toBe('http://localhost:12000');
    });

  });

  describe('capabilities and operator', () => {
    const GRANT = [{ with: { domain: 'agent', pointers: ['*'] }, can: ['READ'] }];
    /** A grant-shaped JWT carrying `payload` — the decode reads only the middle part. */
    const grantJwt = (payload: object) =>
      `a.${btoa(JSON.stringify(payload)).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '')}.c`;

    it('reads the grant out of the session token', () => {
      setLocal('ad4m-token', grantJwt({ capabilities: { capabilities: GRANT } }));
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.capabilities).toEqual(GRANT);
      expect(conn.operator).toBe(false);
    });

    it('a non-JWT token (the admin credential) is the operator with unknown capabilities', () => {
      setLocal('ad4m-token', 'the-admin-credential');
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.capabilities).toBeNull();
      expect(conn.operator).toBe(true);
    });

    it('no token is the operator case of an executor with no credential configured', () => {
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.capabilities).toBeNull();
      expect(conn.operator).toBe(true);
    });

    it('a garbled JWT decodes to unknown, never to an empty grant', () => {
      setLocal('ad4m-token', 'a.%%%not-base64%%%.c');
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.capabilities).toBeNull();
      expect(conn.operator).toBe(false);
    });

    it('a JWT without a capabilities claim reads as unknown', () => {
      setLocal('ad4m-token', grantJwt({ iss: 'did:example' }));
      const conn = new Ad4mConnect(defaultOptions);
      expect(conn.capabilities).toBeNull();
      expect(conn.operator).toBe(false);
    });
  });

  describe('connect() — standalone mode', () => {
    it('connects, builds client, checks auth', async () => {
      const { checkConnection } = await import('./utils');
      const conn = new Ad4mConnect(defaultOptions);
      const client = await conn.connect();

      expect(checkConnection).toHaveBeenCalledWith('http://localhost:12000');
      expect(conn.ad4mClient).toBeDefined();
      expect(conn.connectionState).toBe('connected');
      expect(conn.authState).toBe('authenticated');
      expect(client).toBe(conn.ad4mClient);
    });

    it('fires connectionstatechange events', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      const states: string[] = [];
      conn.addEventListener('connectionstatechange', (e: any) => states.push(e.detail));
      await conn.connect();
      expect(states).toContain('connecting');
      expect(states).toContain('connected');
    });

    it('fires authstatechange event on success', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      const states: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => states.push(e.detail));
      await conn.connect();
      expect(states).toContain('authenticated');
    });

    it('sets connectionState to error on failure', async () => {
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockRejectedValueOnce(new Error('ECONNREFUSED'));

      const conn = new Ad4mConnect(defaultOptions);
      await expect(conn.connect()).rejects.toThrow('ECONNREFUSED');
      expect(conn.connectionState).toBe('error');
    });
  });

  describe('connectWhenReachable()', () => {
    it('keeps trying a stored session until its node answers, then authenticates', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockClear();
      (checkConnection as any)
        .mockRejectedValueOnce(new Error('ECONNREFUSED'))
        .mockRejectedValueOnce(new Error('ECONNREFUSED'));
      const conn = new Ad4mConnect(defaultOptions);
      const client = await conn.connectWhenReachable({ initialDelayMs: 1, maxDelayMs: 2 });
      expect(checkConnection).toHaveBeenCalledTimes(3);
      expect(client).toBe(conn.ad4mClient);
      expect(conn.authState).toBe('authenticated');
      expect(conn.token).toBe('saved-jwt');
    });

    it('stops when aborted, without connecting', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockClear();
      const conn = new Ad4mConnect(defaultOptions);
      const controller = new AbortController();
      const result = conn.connectWhenReachable({ signal: controller.signal, initialDelayMs: 60_000 });
      controller.abort();
      await expect(result).resolves.toBeUndefined();
      expect(checkConnection).not.toHaveBeenCalled();
    });

    it('stops once the user picks another node, so the stored token never goes to it', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      setLocal('ad4m-url', 'http://localhost:12000');
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockClear();
      vi.mocked(Ad4mClient).mockClear();
      const conn = new Ad4mConnect(defaultOptions);
      const result = conn.connectWhenReachable({ initialDelayMs: 1 });
      // The host browser points the element at a hosting node and persists it before the retry's
      // next try (`proceedToAuth` in web.ts).
      conn.url = 'https://other-host.example';
      setLocal('ad4m-url', 'https://other-host.example');
      await expect(result).resolves.toBeUndefined();
      expect(checkConnection).not.toHaveBeenCalled();
      expect(vi.mocked(Ad4mClient).mock.calls.filter(([, token]) => token === 'saved-jwt')).toEqual([]);
    });

    /** A try held in its health check; the client it opens is its own, so the test can tell it apart. */
    const holdTryInHealthCheck = async () => {
      setLocal('ad4m-token', 'saved-jwt');
      setLocal('ad4m-url', 'http://localhost:12000');
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockClear();
      let releaseHealth!: () => void;
      (checkConnection as any).mockImplementationOnce(() => new Promise<void>((resolve) => (releaseHealth = resolve)));
      const staleClient = { ...mockClientInstance, close: vi.fn(), onAuthFailed: vi.fn() };
      vi.mocked(Ad4mClient).mockImplementationOnce(() => staleClient as any);
      const conn = new Ad4mConnect(defaultOptions);
      const authStates: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => authStates.push(e.detail));
      return { conn, staleClient, authStates, checkConnection, release: () => releaseHealth() };
    };

    it('gives up a try in flight when aborted, leaving the connection alone', async () => {
      const { conn, staleClient, authStates, checkConnection, release } = await holdTryInHealthCheck();
      const controller = new AbortController();
      const result = conn.connectWhenReachable({ signal: controller.signal, initialDelayMs: 1 });
      await vi.waitFor(() => expect(checkConnection).toHaveBeenCalled());
      controller.abort();
      release();
      await expect(result).resolves.toBeUndefined();
      expect(staleClient.close).toHaveBeenCalled();
      expect(staleClient.onAuthFailed).not.toHaveBeenCalled();
      expect(conn.ad4mClient).toBeUndefined();
      expect(authStates).toEqual([]);
    });

    it('gives up a try in flight once the user picks another node', async () => {
      const { conn, staleClient, authStates, checkConnection, release } = await holdTryInHealthCheck();
      const result = conn.connectWhenReachable({ initialDelayMs: 1 });
      await vi.waitFor(() => expect(checkConnection).toHaveBeenCalled());
      conn.url = 'https://other-host.example';
      release();
      await expect(result).resolves.toBeUndefined();
      expect(staleClient.close).toHaveBeenCalled();
      expect(conn.ad4mClient).toBeUndefined();
      expect(authStates).toEqual([]);
      expect(vi.mocked(Ad4mClient).mock.calls.filter(([url]) => url === 'https://other-host.example')).toEqual([]);
    });

    it('gives up a try in flight once a new login stores another token', async () => {
      const { conn, staleClient, authStates, checkConnection, release } = await holdTryInHealthCheck();
      const result = conn.connectWhenReachable({ initialDelayMs: 1 });
      await vi.waitFor(() => expect(checkConnection).toHaveBeenCalled());
      conn.token = 'new-login-jwt';
      release();
      await expect(result).resolves.toBeUndefined();
      expect(staleClient.close).toHaveBeenCalled();
      expect(conn.ad4mClient).toBeUndefined();
      expect(authStates).toEqual([]);
      expect(conn.token).toBe('new-login-jwt');
    });

    it('tries again when the executor answers but cannot yet say whether the token holds', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      setLocal('ad4m-url', 'http://localhost:12000');
      mockAgent.status.mockRejectedValueOnce(new Error('timed out'));
      const conn = new Ad4mConnect(defaultOptions);
      const authStates: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => authStates.push(e.detail));
      const client = await conn.connectWhenReachable({ initialDelayMs: 1, maxDelayMs: 2 });
      expect(client).toBeDefined();
      expect(mockAgent.status).toHaveBeenCalledTimes(2);
      expect(authStates).toEqual(['authenticated']);
      expect(conn.token).toBe('saved-jwt');
    });

    it('stops at a refused token instead of trying it again', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      setLocal('ad4m-url', 'http://localhost:12000');
      mockAgent.status.mockRejectedValueOnce(new RpcError(401, 'Unauthorized access'));
      mockAgent.isLocked.mockRejectedValueOnce(new RpcError(401, 'Unauthorized access'));
      const conn = new Ad4mConnect(defaultOptions);
      const authStates: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => authStates.push(e.detail));
      await conn.connectWhenReachable({ initialDelayMs: 1, maxDelayMs: 2 });
      expect(mockAgent.status).toHaveBeenCalledTimes(1);
      expect(authStates).toEqual(['unauthenticated']);
      expect(conn.token).toBe('');
    });

    it('stops at a token that holds but lacks the capabilities, keeping it', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      setLocal('ad4m-url', 'http://localhost:12000');
      mockAgent.status.mockRejectedValueOnce(new RpcError(403, 'Capability is not matched'));
      mockAgent.isLocked.mockRejectedValueOnce(new RpcError(403, 'Capability is not matched'));
      const conn = new Ad4mConnect(defaultOptions);
      const authStates: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => authStates.push(e.detail));
      await conn.connectWhenReachable({ initialDelayMs: 1, maxDelayMs: 2 });
      expect(mockAgent.status).toHaveBeenCalledTimes(1);
      expect(authStates).toEqual(['unauthenticated']);
      expect(conn.token).toBe('saved-jwt');
    });

    it('keeps trying through a server error while the executor starts, keeping the token', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      setLocal('ad4m-url', 'http://localhost:12000');
      mockAgent.status.mockClear();
      mockAgent.status
        .mockRejectedValueOnce(new RpcError(500, 'conductor not ready'))
        .mockResolvedValueOnce(agentStatus({ isInitialized: true, isUnlocked: true }));
      mockAgent.isLocked.mockRejectedValueOnce(new RpcError(500, 'conductor not ready'));
      const conn = new Ad4mConnect(defaultOptions);
      const authStates: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => authStates.push(e.detail));
      const client = await conn.connectWhenReachable({ initialDelayMs: 1, maxDelayMs: 2 });
      expect(client).toBe(conn.ad4mClient);
      expect(mockAgent.status).toHaveBeenCalledTimes(2);
      expect(authStates).toEqual(['authenticated']);
      expect(conn.token).toBe('saved-jwt');
    });

    it("keeps trying through the client's own RPC timeout (408), keeping the token", async () => {
      setLocal('ad4m-token', 'saved-jwt');
      setLocal('ad4m-url', 'http://localhost:12000');
      mockAgent.status.mockClear();
      mockAgent.status
        .mockRejectedValueOnce(new RpcError(408, "RPC call 'agent.status' timed out after 30000ms"))
        .mockResolvedValueOnce(agentStatus({ isInitialized: true, isUnlocked: true }));
      mockAgent.isLocked.mockRejectedValueOnce(new RpcError(408, "RPC call 'agent.isLocked' timed out after 30000ms"));
      const conn = new Ad4mConnect(defaultOptions);
      const authStates: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => authStates.push(e.detail));
      const client = await conn.connectWhenReachable({ initialDelayMs: 1, maxDelayMs: 2 });
      expect(client).toBe(conn.ad4mClient);
      expect(mockAgent.status).toHaveBeenCalledTimes(2);
      expect(authStates).toEqual(['authenticated']);
      expect(conn.token).toBe('saved-jwt');
    });

    it('resolves undefined at once in embedded mode, without connecting', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      const { checkConnection, isEmbedded } = await import('./utils');
      (checkConnection as any).mockClear();
      (isEmbedded as any).mockReturnValueOnce(true);
      const conn = new Ad4mConnect(defaultOptions);
      const timedOut = Symbol('timed out');
      const result = await Promise.race([
        conn.connectWhenReachable({ initialDelayMs: 1 }),
        new Promise((resolve) => setTimeout(() => resolve(timedOut), 200)),
      ]);
      expect(result).toBeUndefined();
      expect(checkConnection).not.toHaveBeenCalled();
    });

    it('leaves no abort listener behind per try', async () => {
      setLocal('ad4m-token', 'saved-jwt');
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockClear();
      (checkConnection as any)
        .mockRejectedValueOnce(new Error('ECONNREFUSED'))
        .mockRejectedValueOnce(new Error('ECONNREFUSED'));
      const controller = new AbortController();
      const add = vi.spyOn(controller.signal, 'addEventListener');
      const remove = vi.spyOn(controller.signal, 'removeEventListener');
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connectWhenReachable({ signal: controller.signal, initialDelayMs: 1, maxDelayMs: 2 });
      expect(add).toHaveBeenCalledTimes(3);
      expect(remove).toHaveBeenCalledTimes(3);
    });
  });

  describe('connect() — round trips', () => {
    /*
      Every standalone connect waited on the health check before opening the socket, then asked
      isLocked, then status — three round trips before an app could make its first call. The health
      check now runs beside the auth read, and an unlocked session answers in one call.
    */
    it('asks for status without waiting on the health check', async () => {
      setLocal('ad4m-url', 'http://localhost:12000');
      const { checkConnection } = await import('./utils');
      let releaseHealth!: () => void;
      (checkConnection as any).mockImplementationOnce(() => new Promise<void>((resolve) => (releaseHealth = resolve)));
      mockAgent.status.mockResolvedValueOnce(agentStatus({ isInitialized: true, isUnlocked: true }));

      const conn = new Ad4mConnect(defaultOptions);
      const connecting = conn.connect();
      await vi.waitFor(() => expect(mockAgent.status).toHaveBeenCalled());
      releaseHealth();
      await connecting;

      expect(conn.authState).toBe('authenticated');
    });

    it('does not ask isLocked when status says the wallet is unlocked', async () => {
      mockAgent.status.mockResolvedValueOnce(agentStatus({ isInitialized: true, isUnlocked: true }));
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(mockAgent.isLocked).not.toHaveBeenCalled();
      expect(conn.authState).toBe('authenticated');
    });

    it('reads a locked wallet from status alone', async () => {
      mockAgent.status.mockResolvedValueOnce(agentStatus({ isInitialized: true, isUnlocked: false }));
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(mockAgent.isLocked).not.toHaveBeenCalled();
      expect(conn.authState).toBe('locked');
    });

    it('reads a status without isUnlocked as locked, without asking isLocked', async () => {
      // AgentStatus turns a missing flag into false, so no status answer is ambiguous.
      mockAgent.status.mockResolvedValueOnce(agentStatus({ isInitialized: true }));
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(mockAgent.isLocked).not.toHaveBeenCalled();
      expect(conn.authState).toBe('locked');
    });

    it('reads a node with no agent yet as locked', async () => {
      // isInitialized decides on its own, whatever isUnlocked says.
      mockAgent.status.mockResolvedValueOnce(agentStatus({ isInitialized: false, isUnlocked: true }));
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(mockAgent.isLocked).not.toHaveBeenCalled();
      expect(conn.authState).toBe('locked');
    });

    it('reports a locked wallet, not a bad token, when status is refused', async () => {
      // isLocked needs no capability, so it can tell the two apart where status cannot.
      mockAgent.status.mockRejectedValueOnce(new RpcError(403, 'InvalidSignature'));
      mockAgent.isLocked.mockResolvedValueOnce(true);
      setLocal('ad4m-token', 'kept-token');
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(conn.authState).toBe('locked');
      expect(conn.token).toBe('kept-token');
    });

    it('applies nothing from the auth read when the health check fails', async () => {
      setLocal('ad4m-url', 'http://localhost:12000');
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockRejectedValueOnce(new Error('Not an AD4M executor'));
      mockAgent.status.mockRejectedValueOnce(new RpcError(403, 'InvalidSignature'));
      setLocal('ad4m-token', 'kept-token');
      const conn = new Ad4mConnect(defaultOptions);
      const auth: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => auth.push(e.detail));

      await expect(conn.connect()).rejects.toThrow('Not an AD4M executor');
      expect(conn.connectionState).toBe('error');
      expect(conn.token).toBe('kept-token');
      expect(auth).toEqual([]);
    });

    it('throws the health error without waiting for an auth read that never settles', async () => {
      setLocal('ad4m-url', 'http://localhost:12000');
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockRejectedValueOnce(new Error('Not an AD4M executor'));
      // An unreachable socket: the auth read hangs.
      mockAgent.status.mockImplementationOnce(() => new Promise(() => {}));
      const conn = new Ad4mConnect(defaultOptions);

      await expect(conn.connect()).rejects.toThrow('Not an AD4M executor');
      expect(conn.connectionState).toBe('error');
    });
  });

  describe('connect() — token and unchecked URLs', () => {
    // ApiClient puts the token in the socket URL, so it must not reach a URL /health has not accepted.
    it('opens no socket to a URL other than the stored one until /health accepts it', async () => {
      const { checkConnection } = await import('./utils');
      let releaseHealth!: () => void;
      (checkConnection as any).mockImplementationOnce(() => new Promise<void>((resolve) => (releaseHealth = resolve)));
      setLocal('ad4m-token', 'remote-jwt');
      setLocal('ad4m-url', 'https://remote.example');
      const conn = new Ad4mConnect({ ...defaultOptions, url: 'http://localhost:12000' });

      const connecting = conn.connect();
      await vi.waitFor(() => expect(checkConnection).toHaveBeenCalledWith('http://localhost:12000'));
      expect(Ad4mClient).not.toHaveBeenCalled();

      releaseHealth();
      await connecting;
      expect(Ad4mClient).toHaveBeenCalledWith('http://localhost:12000', 'remote-jwt');
      expect(getLocal('ad4m-url')).toBe('http://localhost:12000');
      expect(conn.authState).toBe('authenticated');
    });

    it('never opens a socket to an unchecked URL that fails /health', async () => {
      const { checkConnection } = await import('./utils');
      (checkConnection as any).mockRejectedValueOnce(new Error('Not an AD4M executor'));
      setLocal('ad4m-token', 'remote-jwt');
      const conn = new Ad4mConnect({ ...defaultOptions, url: 'http://localhost:12000' });

      await expect(conn.connect()).rejects.toThrow('Not an AD4M executor');
      expect(Ad4mClient).not.toHaveBeenCalled();
      expect(getLocal('ad4m-url')).toBeFalsy();
    });

    it('opens the socket beside the health check for the stored URL', async () => {
      const { checkConnection } = await import('./utils');
      let releaseHealth!: () => void;
      (checkConnection as any).mockImplementationOnce(() => new Promise<void>((resolve) => (releaseHealth = resolve)));
      setLocal('ad4m-token', 'local-jwt');
      setLocal('ad4m-url', 'http://localhost:12000');
      const conn = new Ad4mConnect(defaultOptions);

      const connecting = conn.connect();
      await vi.waitFor(() => expect(Ad4mClient).toHaveBeenCalledWith('http://localhost:12000', 'local-jwt'));
      releaseHealth();
      await connecting;
      expect(conn.authState).toBe('authenticated');
    });
  });

  describe('checkAuth()', () => {
    it('sets auth to locked when agent is locked', async () => {
      mockAgent.status.mockResolvedValueOnce(agentStatus({ isInitialized: true, isUnlocked: false }));

      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(conn.authState).toBe('locked');
    });

    /** The client connect() ends on was built with this token. */
    const lastClientToken = () => (Ad4mClient as any).mock.calls.at(-1)[1];

    it.each([
      ['an InvalidSignature (403)', new RpcError(403, 'InvalidSignature')],
      ['an ExpiredSignature (403)', new RpcError(403, 'ExpiredSignature')],
      ['a revoked token (403)', new RpcError(403, 'Unauthorized access')],
      ['an expired or revoked token (401)', new RpcError(401, 'Unauthorized access: the token expired or was revoked')],
    ])('clears the token and rebuilds the client without it on %s', async (_, refusal) => {
      mockAgent.isLocked.mockResolvedValueOnce(false);
      mockAgent.status.mockRejectedValueOnce(refusal);

      setLocal('ad4m-token', 'bad-token');
      setLocal('ad4m-url', 'http://localhost:12000');
      const conn = new Ad4mConnect(defaultOptions);
      const client = await conn.connect();
      expect(conn.token).toBe('');
      expect(getLocal('ad4m-token')).toBeFalsy();
      expect(Ad4mClient).toHaveBeenNthCalledWith(1, 'http://localhost:12000', 'bad-token');
      expect(lastClientToken()).toBe('');
      expect(client).toBe(conn.ad4mClient);
      expect(conn.authState).toBe('unauthenticated');
    });

    it('keeps a token that only lacks the capability for agent.status (403)', async () => {
      mockAgent.isLocked.mockResolvedValueOnce(false);
      mockAgent.status.mockRejectedValueOnce(
        new RpcError(403, 'Capability is not matched, you have capabilities: [], expected: agent READ'),
      );
      setLocal('ad4m-token', 'narrow-token');
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(conn.token).toBe('narrow-token');
      expect(getLocal('ad4m-token')).toBe('narrow-token');
      expect(Ad4mClient).toHaveBeenCalledTimes(1);
    });

    it('keeps the token when status fails for another reason', async () => {
      mockAgent.status.mockRejectedValueOnce(new RpcError(500, 'conductor not ready'));
      setLocal('ad4m-token', 'good-token');
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(conn.token).toBe('good-token');
      expect(getLocal('ad4m-token')).toBe('good-token');
      expect(Ad4mClient).toHaveBeenCalledTimes(1);
      expect(conn.authState).toBe('unauthenticated');
    });

    it('reads the locked-wallet refusal from the RpcError body', async () => {
      mockAgent.status.mockRejectedValueOnce(
        new RpcError(500, 'Cannot extractByTags from a ciphered wallet. You must unlock first.'),
      );
      setLocal('ad4m-token', 'kept-token');
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(mockAgent.isLocked).not.toHaveBeenCalled();
      expect(conn.authState).toBe('locked');
      expect(conn.token).toBe('kept-token');
    });

    // While the executor's wallet is locked it closes every socket with 1013 and this reason;
    // the SDK rejects with it as a 503. The token is still good: keep it and read `locked`.
    it('keeps the token and reads locked while the executor wallet is locked', async () => {
      const locked = new RpcError(503, 'Executor is locked: ask the operator to unlock it, then reconnect');
      mockAgent.status.mockRejectedValueOnce(locked);
      setLocal('ad4m-token', 'good-token');
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(conn.authState).toBe('locked');
      expect(conn.token).toBe('good-token');
      expect(getLocal('ad4m-token')).toBe('good-token');
    });

    it('moves to unauthenticated and drops the token when the client loses auth mid-session', async () => {
      setLocal('ad4m-token', 'live-token');
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(conn.authState).toBe('authenticated');
      const authStates: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => authStates.push(e.detail));

      const onAuthFailed = mockClientInstance.onAuthFailed.mock.calls.at(-1)![0];
      onAuthFailed('Unauthorized access: the token expired or was revoked');

      expect(conn.token).toBe('');
      expect(getLocal('ad4m-token')).toBeFalsy();
      expect(lastClientToken()).toBe('');
      expect(mockClientInstance.close).toHaveBeenCalled();
      expect(authStates).toEqual(['unauthenticated']);
    });
  });

  describe('disconnect()', () => {
    it('clears client, token, and host state', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(conn.ad4mClient).toBeDefined();

      await conn.disconnect();
      expect(conn.ad4mClient).toBeUndefined();
      expect(conn.token).toBe('');
      expect(conn.connectedHost).toBeNull();
      expect(conn.userInfo).toBeNull();
      expect(conn.authState).toBe('unauthenticated');
      expect(conn.connectionState).toBe('not-connected');
    });

    it('fires authstatechange and connectionstatechange events', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();

      const authStates: string[] = [];
      const connStates: string[] = [];
      conn.addEventListener('authstatechange', (e: any) => authStates.push(e.detail));
      conn.addEventListener('connectionstatechange', (e: any) => connStates.push(e.detail));
      await conn.disconnect();

      expect(authStates).toContain('unauthenticated');
      expect(connStates).toContain('not-connected');
    });
  });

  describe('setConnectedHost()', () => {
    it('stores host and persists to localStorage', () => {
      const conn = new Ad4mConnect(defaultOptions);
      const host = { id: '1', name: 'Test Host', url: 'http://host:12000', profilePicUrl: '', location: 'US', rates: [], aiModels: [] };
      conn.setConnectedHost(host);
      expect(conn.connectedHost).toEqual(host);
      const stored = getLocal('ad4m-last-host');
      expect(stored).toBeTruthy();
      expect(JSON.parse(stored!)).toMatchObject({ id: '1', name: 'Test Host', url: 'http://host:12000' });
    });
  });

  describe('requestCapability()', () => {
    it('delegates to ad4mClient.agent.requestCapability', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      const reqId = await conn.requestCapability();
      expect(reqId).toBe('req-123');
      expect(conn.requestId).toBe('req-123');
    });

    it('sends the request from a client without the token when invalidateToken is true', async () => {
      setLocal('ad4m-token', 'old-token');
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(Ad4mClient).toHaveBeenLastCalledWith('http://localhost:12000', 'old-token');

      let tokenOfRequestingClient: string | undefined;
      mockAgent.requestCapability.mockImplementationOnce(async () => {
        tokenOfRequestingClient = (Ad4mClient as any).mock.calls.at(-1)[1];
        return 'req-123';
      });
      await conn.requestCapability(true);

      expect(tokenOfRequestingClient).toBe('');
      expect(conn.token).toBe('');
      expect(getLocal('ad4m-token')).toBeFalsy();
      expect(conn.requestId).toBe('req-123');
    });
  });

  describe('verifyLocalAd4mCode()', () => {
    it('returns false if requestId is missing', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      conn.requestId = undefined;
      const result = await conn.verifyLocalAd4mCode('123456');
      expect(result).toBe(false);
    });

    it('generates JWT and reconnects on valid code', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      conn.requestId = 'req-123';
      const result = await conn.verifyLocalAd4mCode('123456');
      expect(result).toBe(true);
      expect(conn.token).toBe('jwt-token');
    });
  });

  describe('remote auth methods', () => {
    it('isMultiUser() queries runtime', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      const result = await conn.isMultiUser();
      expect(result).toBe(true);
    });

    it('submitEmail() sends verification request', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      const result = await conn.submitEmail('test@test.com');
      expect(result.success).toBe(true);
    });

    it('verifyEmailCode() stores token and connects', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      const result = await conn.verifyEmailCode('test@test.com', '123456');
      expect(result).toBe(true);
      expect(conn.token).toBe('jwt-from-email');
    });

    it('loginWithPassword() stores token and connects', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      const result = await conn.loginWithPassword('test@test.com', 'password');
      expect(result).toBe(true);
      expect(conn.token).toBe('jwt-from-login');
    });

    it('createAccount() creates user, logs in, and connects', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      const result = await conn.createAccount('new@test.com', 'password');
      expect(result).toBe(true);
      expect(conn.token).toBe('jwt-from-login');
    });
  });

  describe('credits', () => {
    it('startCreditSubscription() reads once, dispatches userinfochange, and userInfo follows the entry', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      expect(conn.userInfo).toBeNull();

      const events: any[] = [];
      conn.addEventListener('userinfochange', (e: any) => events.push(e.detail));
      conn.startCreditSubscription();
      await vi.waitFor(() => expect(events.length).toBe(1));

      expect(events[0]).toMatchObject({ email: 'test@test.com', remainingCredits: 100 });
      expect(conn.userInfo).toMatchObject({ email: 'test@test.com', remainingCredits: 100, hotWalletAddress: '0x123' });
      expect(hosting.request).toHaveBeenCalledTimes(1);
    });

    it('a pushed value dispatches userinfochange and creditlow, with no request', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      const seen: string[] = [];
      conn.addEventListener('userinfochange', () => seen.push('userinfochange'));
      conn.addEventListener('creditlow', () => seen.push('creditlow'));
      conn.addEventListener('creditdepleted', () => seen.push('creditdepleted'));
      conn.startCreditSubscription();
      await vi.waitFor(() => expect(seen).toEqual(['userinfochange']));

      hosting.push({ email: 'test@test.com', remainingCredits: '0', hotWalletAddress: null, freeAccess: false });
      expect(seen.slice(1)).toEqual(['userinfochange', 'creditdepleted', 'creditlow']);
      expect(conn.userInfo).toMatchObject({ remainingCredits: 0, hotWalletAddress: null });
      expect(hosting.request).toHaveBeenCalledTimes(1);
    });

    it('startCreditSubscription() keeps one listener however often it runs, and disconnect() releases it', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      conn.startCreditSubscription();
      conn.startCreditSubscription();
      expect(hosting.listeners.size).toBe(1);

      await conn.disconnect();
      expect(hosting.listeners.size).toBe(0);
      expect(conn.userInfo).toBeNull();
    });

    it('follows the credits to the client that replaces the first', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      conn.startCreditSubscription();
      await vi.waitFor(() => expect(conn.userInfo).not.toBeNull());
      expect(hosting.listeners.size).toBe(1);

      // The next client has its own entry.
      const second = Object.create(hosting, {
        listeners: { value: new Set() },
        snapshot: { value: { state: 'fresh', value: undefined, error: undefined, initial: false }, writable: true },
      });
      const original = mockAgent.hostingUserInfo;
      mockAgent.hostingUserInfo = () => second;
      try {
        (conn as any).buildClient();
        expect(hosting.listeners.size).toBe(0);
        expect(second.listeners.size).toBe(1);
        const events: any[] = [];
        conn.addEventListener('userinfochange', (e: any) => events.push(e.detail));
        second.push({ email: 'new@test.com', remainingCredits: '7', hotWalletAddress: null, freeAccess: false });
        expect(events).toHaveLength(1);
        expect(events[0]).toMatchObject({ email: 'new@test.com', remainingCredits: 7 });
      } finally {
        mockAgent.hostingUserInfo = original;
      }
    });

    it('does not start the credit subscription for a client replaced before it was asked for', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      (conn as any).buildClient();
      expect(hosting.listeners.size).toBe(0);
    });

    it('reads again 30 s after a failed hosting.info read, and stops when released', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      vi.useFakeTimers();
      try {
        conn.startCreditSubscription();
        await vi.advanceTimersByTimeAsync(0);
        expect(hosting.request).toHaveBeenCalledTimes(1);

        hosting.fail(new Error('down'));
        await vi.advanceTimersByTimeAsync(29_000);
        expect(hosting.request).toHaveBeenCalledTimes(1);
        await vi.advanceTimersByTimeAsync(1_000);
        expect(hosting.request).toHaveBeenCalledTimes(2);
        expect(hosting.getSnapshot().state).toBe('fresh');

        // A second failure, then a disconnect: no further read.
        hosting.fail(new Error('down'));
        await conn.disconnect();
        await vi.advanceTimersByTimeAsync(60_000);
        expect(hosting.request).toHaveBeenCalledTimes(2);
      } finally {
        vi.useRealTimers();
      }
    });

    it('sends no hosting.info request after the first in 10 idle minutes', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await conn.connect();
      vi.useFakeTimers();
      try {
        conn.startCreditSubscription();
        await vi.advanceTimersByTimeAsync(10 * 60_000);
        expect(hosting.request).toHaveBeenCalledTimes(1);
      } finally {
        vi.useRealTimers();
      }
    });
  });

  describe('requestTopUp()', () => {
    it('throws when not connected', async () => {
      const conn = new Ad4mConnect(defaultOptions);
      await expect(conn.requestTopUp(100)).rejects.toThrow('Not connected');
    });
  });
});
