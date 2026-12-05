// A `CompressionStream('brotli')` / `DecompressionStream('brotli')` fallback for the Worker that
// runs the languages. server-link-language seals each commit batch as brotli before it encrypts
// it (`new CompressionStream('brotli')`); Node has brotli in CompressionStream, Chromium (158)
// does not. The language bundle cannot change (its hash is its address: a new bundle is a new
// language, and the neighbourhoods on staging use the old one), so the host gives the bundle a
// brotli it can use.
//
// `installBrotliShim` feature-detects: if the scope's CompressionStream accepts 'brotli', it does
// nothing. Otherwise it wraps both constructors: 'brotli' gets a TransformStream over a Wasm
// brotli (brotli-wasm, the Google C library); every other format goes to the native class.
// The Wasm loads on the first brotli stream only, not at Worker start.
//
// Format: the stream collects its input and compresses (or decompresses) it at the end, in one
// call. Brotli is a standard format (RFC 7932), so Node's zlib decodes what this writes and the
// other way round (tests/web-executor/brotli-shim.test.mjs checks both). One batch is small; a
// streaming encoder is not needed for it.

/** The two calls the shim needs from a brotli implementation. */
export interface Brotli {
  compress(input: Uint8Array): Uint8Array
  decompress(input: Uint8Array): Uint8Array
}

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

function brotliStream(load: () => Promise<Brotli>, op: 'compress' | 'decompress'): TransformStream<BufferSource, Uint8Array> {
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
      controller.enqueue(brotli[op](input))
    },
  })
}

/**
 * Gives `scope` brotli in CompressionStream and DecompressionStream when it has none.
 * `load` answers the brotli implementation; it runs once, on the first brotli stream.
 * Returns true when it installed the shim, false when the scope has native brotli (or no
 * CompressionStream at all, which the shim does not provide).
 */
export function installBrotliShim(scope: Scope, load: () => Promise<Brotli>, force = false): boolean {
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
      if (format === 'brotli') return brotliStream(once, op)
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
