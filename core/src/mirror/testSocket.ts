export type Msg = Record<string, any>

/**
 * Test only: a socket class that answers each request from `Sock.handle`; a returned promise holds the reply.
 * Each call returns a new class, so `instances` and `handle` are not shared between suites.
 */
export function createTestSocket() {
    return class Sock {
        static instances: Sock[] = []
        static handle: (msg: Msg, sock: Sock) => unknown = () => ({})
        readyState = 0
        sent: Msg[] = []
        onopen: (() => void) | null = null
        onmessage: ((ev: { data: string }) => void) | null = null
        onerror: ((ev: unknown) => void) | null = null
        onclose: ((ev: { code: number; reason: string }) => void) | null = null

        constructor(public url: string) {
            Sock.instances.push(this)
            Promise.resolve().then(() => this.open())
        }
        open() { this.readyState = 1; this.onopen?.() }
        close() { this.drop() }
        drop() { this.readyState = 3; this.onclose?.({ code: 1006, reason: '' }) }
        send(data: string) {
            const msg = JSON.parse(data)
            this.sent.push(msg)
            if (msg.type === 'ping') return this.reply({ type: 'pong' })
            if (msg.type === 'events.watch') return this.reply({ id: msg.id, result: {} })
            Promise.resolve()
                .then(() => Sock.handle(msg, this))
                .then(
                    (result) => { if (this.readyState === 1) this.reply({ id: msg.id, result }) },
                    (e: Error) => { if (this.readyState === 1) this.reply({ id: msg.id, error: { code: 500, message: e.message } }) },
                )
        }
        reply(msg: Msg) { this.onmessage?.({ data: JSON.stringify(msg) }) }
    }
}
