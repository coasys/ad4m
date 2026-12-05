// A `CompressionStream('brotli')` / `DecompressionStream('brotli')` fallback for the Worker that
// runs the languages. server-link-language seals each commit batch as brotli before it encrypts
// it (`new CompressionStream('brotli')`); Node has brotli in CompressionStream, Chromium (158)
// does not. The language bundle cannot change (its hash is its address: a new bundle is a new
// language, and the neighbourhoods on staging use the old one), so the host gives the bundle a
// brotli it can use.
//
// `installBrotliShim` feature-detects: if the scope's CompressionStream accepts 'brotli', it does
// nothing. Otherwise it wraps both constructors: 'brotli' gets a TransformStream over a Wasm
// brotli (brotli-wasm: the Rust `brotli` crate compiled to Wasm); every other format goes to the native class.
// The Wasm loads on the first brotli stream only, not at Worker start.
//
// Compress: the stream collects its input and compresses it at the end, in one call. Our own
// batches are small; a streaming encoder is not needed for them.
// Decompress: streams. Input comes from other room members, so it is untrusted: a few KB of
// brotli can expand to gigabytes. Each input chunk goes through brotli-wasm's DecompressStream
// in bounded steps (64 KiB of output per step), and each step is enqueued as it is produced, so
// a consumer that cancels (server-link-language stops at 10 MiB) stops the work early. The shim
// also has a hard cap (`maxDecompressedBytes`, default 32 MiB): past it the stream errors.
// Brotli is a standard format (RFC 7932), so Node's zlib decodes what this writes and the other
// way round (tests/web-executor/brotli-shim.test.mjs checks both, and the bomb).

/** The two calls the shim needs from a brotli implementation. */
export interface Brotli {
  compress(input: Uint8Array): Uint8Array
  DecompressStream: new () => {
    decompress(input: Uint8Array, outputSize: number): { buf: Uint8Array; code: number; input_offset: number; free?(): void }
    free(): void
  }
}

export interface BrotliShimOptions {
  /** Output cap of one DecompressionStream('brotli'); past it the stream errors. */
  maxDecompressedBytes?: number
  /** Output bytes per decompression step (one enqueued chunk at most this size). */
  chunkBytes?: number
}

export const DEFAULT_MAX_DECOMPRESSED_BYTES = 32 * 1024 * 1024
const DEFAULT_CHUNK_BYTES = 64 * 1024
// BrotliStreamResultCode in brotli-wasm (pkg.*/brotli_wasm.js: it starts at 1; the .d.ts enum suggests 0).
const RESULT_SUCCESS = 1
const NEEDS_MORE_INPUT = 2
const NEEDS_MORE_OUTPUT = 3

type StreamCtor = new (format: string) => TransformStream<BufferSource, Uint8Array>

interface Scope {
  CompressionStream?: StreamCtor
  DecompressionStream?: StreamCtor
}

/** True when the scope's CompressionStream and DecompressionStream accept 'brotli'. */
export function hasNativeBrotli(scope: Scope): boolean {
  try {
    new scope.CompressionStream!('brotli')
    new scope.DecompressionStream!('brotli')
    return true
  } catch {
    return false
  }
}

const bytes = (chunk: BufferSource): Uint8Array => {
  if (chunk instanceof Uint8Array) return chunk
  if (ArrayBuffer.isView(chunk)) return new Uint8Array(chunk.buffer, chunk.byteOffset, chunk.byteLength)
  if (chunk instanceof ArrayBuffer) return new Uint8Array(chunk)
  // As the native streams: a chunk that is not a BufferSource fails the stream.
  throw new TypeError('The provided value is not of type \'(ArrayBuffer or ArrayBufferView)\'')
}

function compressStream(load: () => Promise<Brotli>): TransformStream<BufferSource, Uint8Array> {
  const parts: Uint8Array[] = []
  return new TransformStream<BufferSource, Uint8Array>({
    transform(chunk) {
      // Copy: the writer may reuse its buffer after the write resolves.
      parts.push(bytes(chunk).slice())
    },
    async flush(controller) {
      const brotli = await load()
      let size = 0
      for (const part of parts) size += part.byteLength
      const input = new Uint8Array(size)
      let at = 0
      for (const part of parts.splice(0)) { input.set(part, at); at += part.byteLength }
      controller.enqueue(brotli.compress(input))
    },
  })
}

// Lets the consumer run (read, or cancel) between two steps.
const yieldToConsumer = () => new Promise<void>((resolve) => setTimeout(resolve, 0))

function decompressStream(load: () => Promise<Brotli>, options: BrotliShimOptions): TransformStream<BufferSource, Uint8Array> {
  const cap = options.maxDecompressedBytes ?? DEFAULT_MAX_DECOMPRESSED_BYTES
  const step = options.chunkBytes ?? DEFAULT_CHUNK_BYTES
  let decoder: InstanceType<Brotli['DecompressStream']> | undefined
  let code = NEEDS_MORE_INPUT
  let total = 0
  let stopped = false
  const free = () => { stopped = true; decoder?.free(); decoder = undefined }
  const run = async (input: Uint8Array, controller: TransformStreamDefaultController<Uint8Array>) => {
    try {
      decoder ??= new (await load()).DecompressStream()
      let offset = 0
      for (;;) {
        if (stopped) return
        if (code === RESULT_SUCCESS) {
          if (offset < input.byteLength) throw new TypeError('Junk found after end of compressed data.')
          return
        }
        const result = decoder.decompress(input.subarray(offset), step)
        offset += result.input_offset
        code = result.code
        const out = result.buf
        ;(result as { free?: () => void }).free?.()
        if (out.byteLength) {
          total += out.byteLength
          if (total > cap) throw new RangeError(`brotli output exceeds ${cap} bytes`)
          controller.enqueue(out)
        }
        if (code === NEEDS_MORE_INPUT) return
        if (code === NEEDS_MORE_OUTPUT && (controller.desiredSize ?? 1) <= 0) await yieldToConsumer()
      }
    } catch (error) {
      free()
      throw error
    }
  }
  return new TransformStream<BufferSource, Uint8Array>({
    // The decoder keeps no reference to the chunk after the call: no copy needed.
    transform: (chunk, controller) => run(bytes(chunk), controller),
    async flush(controller) {
      await run(new Uint8Array(0), controller)
      const done = code === RESULT_SUCCESS
      free()
      if (!done) throw new TypeError('Unexpected end of brotli data.')
    },
    // A cancelled readable (Node 21+, current Chromium) stops the loop and frees the Wasm memory.
    cancel: () => { free() },
  } as Transformer<BufferSource, Uint8Array>)
}

/**
 * Gives `scope` brotli in CompressionStream and DecompressionStream when it has none.
 * `load` answers the brotli implementation; it runs once, on the first brotli stream.
 * Returns true when it installed the shim, false when the scope has native brotli (or no
 * CompressionStream at all, which the shim does not provide).
 */
export function installBrotliShim(scope: Scope, load: () => Promise<Brotli>, force = false, options: BrotliShimOptions = {}): boolean {
  const NativeC = scope.CompressionStream
  const NativeD = scope.DecompressionStream
  if (!NativeC || !NativeD) return false
  if (!force && hasNativeBrotli(scope)) return false
  let loaded: Promise<Brotli> | undefined
  const once = () => {
    loaded ??= load().catch((error) => { loaded = undefined; throw error })
    return loaded
  }
  // A function, not a class: `new` on it returns the object it answers, so `new
  // CompressionStream('brotli')` is the brotli TransformStream and any other format is the native
  // stream. `instanceof CompressionStream` stays true for the native ones.
  const wrap = (Native: StreamCtor, op: 'compress' | 'decompress'): StreamCtor => {
    function Shim(this: unknown, format: string) {
      if (!new.target) throw new TypeError(`Failed to construct '${Native.name}': Please use the 'new' operator`)
      if (format === 'brotli') return op === 'compress' ? compressStream(once) : decompressStream(once, options)
      return new Native(format)
    }
    Shim.prototype = Native.prototype
    Object.defineProperty(Shim, 'name', { value: Native.name })
    return Shim as unknown as StreamCtor
  }
  scope.CompressionStream = wrap(NativeC, 'compress')
  scope.DecompressionStream = wrap(NativeD, 'decompress')
  return true
}
