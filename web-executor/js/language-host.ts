// The page's language host: owns the languages the Worker serves to the core
// and answers its typed calls. `call(language, export, argsJson)` resolves to
// a JSON string. `EXPORTS` is the fixed export table the core may name — an
// export name is looked up, never evaluated as JavaScript.
//
// No async re-entry across languages: a language's ordered calls are served
// one at a time on its own queue (`web/languages/mod.rs`), and nothing the
// host runs awaits a language's queue at all — concurrent calls included —
// so a call that needed another language call to answer first would deadlock.
// The host functions a language calls mid-call are therefore synchronous
// (`core.host_agent_*`, `core.host_hash`, `core.isLanguageRegistered`), and
// the emit callbacks a link language makes (`emitPerspectiveDiff`,
// `emitSyncStateChange`, `emitTelepresenceSignal`) are fire-and-forget: they
// hand their event to the core and answer before the handler's task runs.
// Nothing a language calls awaits a language answer.

import type { WebExecutorCore } from './worker.ts'

// The flat exports a language may provide (rust-executor
// languages/capability.rs `export_name`), minus the agent-language-only
// identity writes and the token exports. `identityLog` and
// `identityKeyOwner` are the reads `IdentityBackend` makes through the
// channel — the agent language's key-log and key-index answers.
// `handleHolochainSignal` is the HWC bridge's push channel: the conductor
// calls it on the language that registered a DNA when a signal arrives.
export const EXPORTS = [
  'expressionGet',
  'expressionCreate',
  'languageGetSource',
  'perspectiveCommit',
  'perspectiveSyncSync',
  'perspectiveSyncRender',
  'perspectiveSyncCurrentRevision',
  'perspectiveSyncMissing',
  'perspectiveQueryRun',
  'peersSetLocal',
  'peersRemote',
  'telepresenceSetOnlineStatus',
  'telepresenceGetOnlineAgents',
  'telepresenceSendSignal',
  'telepresenceSendBroadcast',
  'handleHolochainSignal',
  'identityLog',
  'identityKeyOwner',
] as const

type ExportName = (typeof EXPORTS)[number]
type ExportFn = (...args: unknown[]) => unknown

/** One language: the flat exports it implements. */
export type HostedLanguage = Partial<Record<ExportName, ExportFn>>

export interface LanguageHost {
  /** Registers `language` under `address`, here and in the core. */
  register(address: string, language: HostedLanguage): void
  /** Drops `address` here and in the core; later calls answer "not registered". */
  unregister(address: string): void
  /** The core's typed call: resolves to the export's result as a JSON string. */
  call(language: string, exportName: string, argsJson: string): Promise<string>
}

export function createLanguageHost(core: WebExecutorCore): LanguageHost {
  const languages = new Map<string, HostedLanguage>()
  return {
    register(address, language) {
      // `registerLanguage` is a synchronous host function: the core knows the
      // language's capabilities now, not at the first call. The module's own
      // `name` fills the handle's name until an install's meta overrides it.
      const declared = (language as { name?: unknown }).name
      core.registerLanguage(
        address,
        EXPORTS.filter((name) => typeof language[name] === 'function'),
        typeof declared === 'string' && declared !== '' ? declared : undefined,
      )
      languages.set(address, language)
    },
    unregister(address) {
      languages.delete(address)
      core.unregisterLanguage(address)
    },
    async call(language, exportName, argsJson) {
      const hosted = languages.get(language)
      if (!hosted) {
        throw new Error(`language not registered: ${language}`)
      }
      const fn = (EXPORTS as readonly string[]).includes(exportName)
        ? hosted[exportName as ExportName]
        : undefined
      if (typeof fn !== 'function') {
        throw new Error(`language ${language} has no export ${exportName}`)
      }
      const args = JSON.parse(argsJson) as unknown[]
      const result = await fn.apply(hosted, args)
      // `undefined` is marked, not collapsed to `null`: for an export whose
      // contract has no `undefined` answer it is a refusal, which the
      // identity reads must tell from a `null` result (`identityLog` with no
      // log answers `null`).
      return JSON.stringify({ ok: result ?? null, undefined: result === undefined })
    },
  }
}

/** The address of the fixture registered at boot. */
export const TEST_FIXTURE_LANGUAGE = 'ad4m-web-test-fixture'

/**
 * The one test fixture of this slice, registered at boot: `expressionGet`
 * answers a canned expression; its callback re-enters `isLanguageRegistered`,
 * a synchronous host function, while the call is in flight.
 */
export function testLanguageFixture(core: WebExecutorCore): HostedLanguage {
  return {
    expressionGet: async (url: unknown) => ({
      author: 'did:example:web-fixture',
      timestamp: '2026-11-26T00:00:00Z',
      data: { url, registered: core.isLanguageRegistered(TEST_FIXTURE_LANGUAGE) },
      proof: { signature: 'fixture' },
    }),
  }
}
