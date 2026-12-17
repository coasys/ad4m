// The key file's home: one IndexedDB object store of named byte strings.
//
// IndexedDB is per origin, so the file is the origin's, as the sealing key is. Every call opens
// the database afresh when the last connection was closed by the browser (`onversionchange`).

const STORE = 'files';

/**
 * @param {string} [name] the database's name
 * @param {IDBFactory} [factory] defaults to `indexedDB`
 * @returns {{ get(key: string): Promise<Uint8Array | null>, put(key: string, value: Uint8Array): Promise<void> }}
 */
export function idbStorage(name = 'coasys-browser-custody', factory = globalThis.indexedDB) {
  if (!factory) throw new Error('this environment has no IndexedDB');
  let opened;
  const db = () =>
    (opened ??= new Promise((resolve, reject) => {
      const request = factory.open(name, 1);
      request.onupgradeneeded = () => request.result.createObjectStore(STORE);
      request.onerror = () => reject(request.error);
      request.onsuccess = () => {
        request.result.onversionchange = () => {
          request.result.close();
          opened = undefined;
        };
        resolve(request.result);
      };
    }).catch((error) => {
      opened = undefined;
      throw error;
    }));
  const run = async (mode, make) => {
    const database = await db();
    return new Promise((resolve, reject) => {
      const tx = database.transaction(STORE, mode);
      const request = make(tx.objectStore(STORE));
      // A put is done when its transaction commits, not when the request succeeds.
      tx.oncomplete = () => resolve(request.result);
      tx.onerror = () => reject(tx.error ?? request.error);
      tx.onabort = () => reject(tx.error ?? new Error('the IndexedDB transaction aborted'));
    });
  };
  return {
    async get(key) {
      const value = await run('readonly', (store) => store.get(key));
      return value === undefined ? null : new Uint8Array(value);
    },
    async put(key, value) {
      await run('readwrite', (store) => store.put(value, key));
    },
  };
}
