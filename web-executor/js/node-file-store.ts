// A file store in a directory, for the Node entry (`startWebExecutor({ files: dir })`): one
// file per core path, named by `encodeURIComponent(path)`. Puts run one after another, so the
// directory sees the core's writes in order; each is a write to a temporary file and a rename.

import { mkdir, readdir, readFile, rename, writeFile } from 'node:fs/promises'
import path from 'node:path'
import type { FileStore } from './file-store.ts'

export async function directoryFileStore(dir: string): Promise<FileStore> {
  await mkdir(dir, { recursive: true })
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
        await writeFile(`${target}.tmp`, copy)
        await rename(`${target}.tmp`, target)
      })
      queue = next.catch(() => {})
      return next
    },
  }
}
