// A file store in a directory, for the Node entry (`startWebExecutor({ files: dir })`): one
// file per core path, named by `encodeURIComponent(path)`. Puts run one after another, so the
// directory sees the core's writes in order; each is a write to a temporary file and a rename.
// Modes as native: the directory 0700, files 0600 (the agent file holds the encrypted wallet).
// A replaced file keeps its mode when that is stricter than 0600.

import { chmod, mkdir, readdir, readFile, rename, stat, writeFile } from 'node:fs/promises'
import path from 'node:path'
import type { FileStore } from './file-store.ts'

export async function directoryFileStore(dir: string): Promise<FileStore> {
  await mkdir(dir, { recursive: true, mode: 0o700 })
  let queue: Promise<unknown> = Promise.resolve()
  return {
    async load() {
      const names = (await readdir(dir)).filter((name) => !name.endsWith('.tmp'))
      return Promise.all(names.map(async (name): Promise<[string, Uint8Array]> =>
        [decodeURIComponent(name), new Uint8Array(await readFile(path.join(dir, name)))]))
    },
    put(file, bytes) {
      const copy = bytes.slice()
      const target = path.join(dir, encodeURIComponent(file))
      const next = queue.then(async () => {
        const existing = await stat(target).then((s) => s.mode & 0o777, () => null)
        const mode = existing === null ? 0o600 : existing & 0o600
        await writeFile(`${target}.tmp`, copy, { mode })
        // writeFile's mode applies only to a new file, and the umask narrows it: set it.
        await chmod(`${target}.tmp`, mode)
        await rename(`${target}.tmp`, target)
      })
      queue = next.catch(() => {})
      return next
    },
  }
}
