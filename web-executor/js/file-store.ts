// The file stores the core's `rt::fs` writes through to (phase A1): the agent file and the
// agent profiles survive a reload. The core loads the store once, before boot
// (`restore_files`), and from then on calls `put` for every file it writes, synchronously and
// in order; its in-memory map stays the truth while the Worker lives.
//
// What is stored is the bytes the core wrote. The agent file's keystore is encrypted with the
// agent's passphrase (the wallet); after a reload the agent is locked until `agent.unlock`.

/** What `restore_files` takes. */
export interface FileStore {
  /** Every stored file, as [path, bytes]. */
  load(): Promise<Array<[string, Uint8Array]>>
  /** Stores one file. Called in write order; must not reorder writes to the same path. */
  put(path: string, bytes: Uint8Array): Promise<void>
}

const OBJECT_STORE = 'files'

const request = <T>(req: IDBRequest<T>): Promise<T> =>
  new Promise((resolve, reject) => {
    req.onsuccess = () => resolve(req.result)
    req.onerror = () => reject(req.error ?? new Error('IndexedDB request failed'))
  })

/**
 * A file store in IndexedDB database `name` (one object store, path → bytes). Each `put` is
 * its own read-write transaction, created at the call: IndexedDB runs read-write transactions
 * on one object store in creation order, so the store sees the core's writes in order.
 * Usable in a window, a dedicated Worker, a SharedWorker and an extension.
 */
export async function indexedDbFileStore(name = 'ad4m-web', idb: IDBFactory = indexedDB): Promise<FileStore> {
  const open = idb.open(name, 1)
  open.onupgradeneeded = () => open.result.createObjectStore(OBJECT_STORE)
  const db = await request(open)
  return {
    async load() {
      const tx = db.transaction(OBJECT_STORE, 'readonly')
      const store = tx.objectStore(OBJECT_STORE)
      const [keys, values] = await Promise.all([request(store.getAllKeys()), request(store.getAll())])
      return keys.map((key, i) => [String(key), new Uint8Array(values[i] as ArrayBuffer)])
    },
    put(path, bytes) {
      // Copy out of the Wasm memory view now: the transaction runs later.
      const copy = bytes.slice().buffer
      const tx = db.transaction(OBJECT_STORE, 'readwrite', { durability: 'strict' } as IDBTransactionOptions)
      tx.objectStore(OBJECT_STORE).put(copy, path)
      return new Promise((resolve, reject) => {
        tx.oncomplete = () => resolve()
        tx.onerror = () => reject(tx.error ?? new Error(`IndexedDB put ${path} failed`))
        tx.onabort = () => reject(tx.error ?? new Error(`IndexedDB put ${path} aborted`))
      })
    },
  }
}

/** A store in memory (tests; a page that wants no persistence passes none instead). */
export function memoryFileStore(files = new Map<string, Uint8Array>()): FileStore & { files: Map<string, Uint8Array> } {
  return {
    files,
    async load() {
      return [...files].map(([path, bytes]) => [path, bytes.slice()])
    },
    async put(path, bytes) {
      files.set(path, bytes.slice())
    },
  }
}

/**
 * Asks the browser to keep this origin's storage under pressure (`navigator.storage.persist`).
 * Window only (the method is not exposed in Workers). Resolves `false` where the API is absent
 * or the browser refuses (incognito, no engagement): the files are then best-effort.
 */
export async function requestPersistentStorage(): Promise<boolean> {
  const storage = (globalThis.navigator as Navigator | undefined)?.storage
  if (!storage?.persist) return false
  try {
    return (await storage.persisted?.()) || (await storage.persist())
  } catch {
    return false
  }
}
