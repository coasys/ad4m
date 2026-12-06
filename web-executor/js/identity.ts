// One name identifies a web executor on an origin. Every per-executor resource is derived from
// it here, so two executors with different names never share storage and two with the same
// name always do:
//
//   lock / channel  the multi-tab Web Lock and BroadcastChannel (multitab.ts)
//   storageLock     the Worker's OPFS ownership lock (browser-worker.ts)
//   files           the IndexedDB database of the core's files (file-store.ts)
//   database        the OPFS SAHPool directory the SQLite database lives in (web::db)

/** The name an executor gets when the page gives none. */
export const DEFAULT_EXECUTOR_NAME = 'ad4m-web'

export interface ExecutorNames {
  name: string
  lock: string
  channel: string
  storageLock: string
  files: string
  database: string
}

/** Every resource name of the executor called `name`. Throws on a name OPFS cannot hold. */
export function executorNames(name: string = DEFAULT_EXECUTOR_NAME): ExecutorNames {
  if (typeof name !== 'string' || name === '' || /[\/\\]/.test(name)) {
    throw new Error(`web executor name ${JSON.stringify(name)}: must be a non-empty string without / or \\`)
  }
  return {
    name,
    lock: name,
    channel: name,
    storageLock: `ad4m-web-storage:${name}`,
    files: name,
    // The default name keeps the original directory so existing users do not lose their data.
    database: name === DEFAULT_EXECUTOR_NAME ? 'ad4m-executor-db' : `ad4m-executor-db-${name}`,
  }
}

/**
 * The executor's name from the page's options. `files` is the older spelling of the same name
 * (`null` still means memory only); a `files` string that differs from `name` is two
 * identities for one executor and is refused.
 */
export function resolveExecutorName(options: { name?: string; files?: string | null }): {
  name: string
  persist: boolean
} {
  const files = options.files
  if (typeof files === 'string' && options.name !== undefined && files !== options.name) {
    throw new Error(
      `web executor: name ${JSON.stringify(options.name)} and files ${JSON.stringify(files)} differ; ` +
        'one name identifies the executor (its lock, IndexedDB and OPFS database): pass only name',
    )
  }
  const name = options.name ?? (typeof files === 'string' ? files : DEFAULT_EXECUTOR_NAME)
  executorNames(name)
  return { name, persist: files !== null }
}
