// The globals a language bundle's realm gets before any bundle evaluates —
// what native's language_bootstrap.js installs inside each Deno isolate. The
// bundles were built against Node and DOM names (built for the native
// executor, whose isolate provides them); the Worker's global scope provides
// neither, and a bundle that references one at module load — Svelte icon
// components guard `class extends HTMLElement` on `typeof HTMLElement ===
// "function"` and leave the base `undefined` otherwise, holochain bundles
// decode embedded DNA with `Buffer.from(.., "base64")` — dies on import.
//
// `import { Buffer } from "buffer"` resolves to Node's builtin under Node
// and to the npm package (the browser polyfill) under the bundler.
import { Buffer } from 'buffer'

const g = globalThis as {
    Buffer?: unknown
    HTMLElement?: unknown
    document?: unknown
    customElements?: unknown
    window?: unknown
}

if (typeof g.Buffer === 'undefined') {
    g.Buffer = Buffer
}

// The DOM stubs are inert: the Icon a Svelte component defines is never
// rendered, it only has to extend a real base class.
if (typeof g.HTMLElement === 'undefined') {
    g.HTMLElement = class HTMLElement {
        shadowRoot = { appendChild() {} }
        attachShadow() {
            return this.shadowRoot
        }
        connectedCallback() {}
        disconnectedCallback() {}
        attributeChangedCallback() {}
    }
}
if (typeof g.document === 'undefined') {
    const noop = () => ({
        textContent: '',
        appendChild() {},
        removeChild() {},
        insertBefore() {
            return this
        },
        setAttribute() {},
        removeAttribute() {},
        addEventListener() {},
        removeEventListener() {},
        classList: { add() {}, remove() {}, toggle() {} },
        style: {},
        childNodes: [],
        firstChild: null,
        nextSibling: null,
        parentNode: null,
    })
    g.document = {
        createElement: () => noop(),
        createTextNode: (t: string) => ({ ...noop(), textContent: t }),
        createElementNS: () => noop(),
        createComment: () => noop(),
        head: noop(),
        body: noop(),
        querySelector: () => null,
        querySelectorAll: () => [],
    }
}
if (typeof g.customElements === 'undefined') {
    g.customElements = {
        define() {},
        get() {
            return undefined
        },
    }
}
if (typeof g.window === 'undefined') {
    g.window = globalThis
}
