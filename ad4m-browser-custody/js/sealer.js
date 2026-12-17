// What seals the seeds at rest: an AES-GCM key made `extractable: false` by WebCrypto and kept in
// IndexedDB (a CryptoKey is structured-cloneable, its bytes are not readable from script). Script
// of the page can still ask it to open a seed, as it can ask for any signature: the seal protects
// the file as stored (a copied profile directory, a leaked backup, a storage dump), not against
// code running in this origin.
//
// A sealed value is `iv (12 bytes) || ciphertext`, with the label as the additional data, so a
// sealed signing seed never opens as the enc seed.

const STORE = 'keys';
const KEY = 'sealing-key';

const open = (factory, name) =>
  new Promise((resolve, reject) => {
    const request = factory.open(name, 1);
    request.onupgradeneeded = () => request.result.createObjectStore(STORE);
    request.onerror = () => reject(request.error);
    request.onsuccess = () => resolve(request.result);
  });

const request = (database, mode, make) =>
  new Promise((resolve, reject) => {
    const tx = database.transaction(STORE, mode);
    const r = make(tx.objectStore(STORE));
    tx.oncomplete = () => resolve(r.result);
    tx.onerror = () => reject(tx.error ?? r.error);
    tx.onabort = () => reject(tx.error ?? new Error('the IndexedDB transaction aborted'));
  });

/**
 * The sealing key, made on first use. Two tabs racing to make it settle on one: the key is
 * stored only if none is there yet, and the loser reads the winner's.
 *
 * @param {string} [name] the database's name (not the key file's)
 * @param {{ indexedDB?: IDBFactory, crypto?: Crypto }} [env]
 */
export async function webCryptoSealer(name = 'coasys-browser-custody-sealing', env = globalThis) {
  const factory = env.indexedDB;
  const subtle = env.crypto?.subtle;
  if (!factory || !subtle) throw new Error('this environment has no IndexedDB or WebCrypto');
  const database = await open(factory, name);
  let key = await request(database, 'readonly', (s) => s.get(KEY));
  if (!key) {
    const made = await subtle.generateKey({ name: 'AES-GCM', length: 256 }, false, ['encrypt', 'decrypt']);
    await new Promise((resolve, reject) => {
      const tx = database.transaction(STORE, 'readwrite');
      const store = tx.objectStore(STORE);
      const existing = store.get(KEY);
      existing.onsuccess = () => {
        if (existing.result === undefined) store.put(made, KEY);
      };
      tx.oncomplete = resolve;
      tx.onerror = () => reject(tx.error);
      tx.onabort = () => reject(tx.error ?? new Error('the IndexedDB transaction aborted'));
    });
    key = await request(database, 'readonly', (s) => s.get(KEY));
  }
  const aad = (label) => new TextEncoder().encode(label);
  return {
    async seal(label, plain) {
      const iv = env.crypto.getRandomValues(new Uint8Array(12));
      const body = new Uint8Array(
        await subtle.encrypt({ name: 'AES-GCM', iv, additionalData: aad(label) }, key, plain),
      );
      const out = new Uint8Array(iv.length + body.length);
      out.set(iv);
      out.set(body, iv.length);
      return out;
    },
    async open(label, sealed) {
      if (sealed.length < 12 + 16) throw new Error('the sealed bytes are too short');
      const plain = await subtle.decrypt(
        { name: 'AES-GCM', iv: sealed.slice(0, 12), additionalData: aad(label) },
        key,
        sealed.slice(12),
      );
      return new Uint8Array(plain);
    },
  };
}
