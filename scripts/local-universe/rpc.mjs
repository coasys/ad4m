// One call to an executor's JSON RPC over its WebSocket (`/api/v1/ws?token=<credential>`): `{id, type, params}` out,
// `{id, result|error}` back. Node's global `WebSocket`; no dependency on the `@coasys/ad4m` build.
import { randomUUID } from 'node:crypto';

/**
 * Calls `method` on the executor at `baseUrl` with `token` (the admin credential). Rejects with the executor's error text;
 * an error the executor answered keeps its `code` and `data` on the Error.
 */
export function rpcCall(baseUrl, token, method, params = {}, { timeout = 30_000 } = {}) {
  return new Promise((resolve, reject) => {
    const socket = new WebSocket(`${baseUrl.replace(/^http/, 'ws')}/api/v1/ws?token=${encodeURIComponent(token)}`);
    const id = randomUUID();
    const timer = setTimeout(() => finish(new Error(`${method} took longer than ${Math.round(timeout / 1000)} s`)), timeout);
    const finish = (error, result) => {
      clearTimeout(timer);
      try {
        socket.close();
      } catch {
        // Already closed.
      }
      if (error) reject(error);
      else resolve(result);
    };
    socket.addEventListener('open', () => socket.send(JSON.stringify({ id, type: method, params })));
    socket.addEventListener('error', () => finish(new Error(`${method}: the socket to ${baseUrl} failed`)));
    socket.addEventListener('close', () => finish(new Error(`${method}: the socket to ${baseUrl} closed before it answered`)));
    socket.addEventListener('message', (event) => {
      const message = JSON.parse(String(event.data));
      if (message.type !== undefined || message.id !== id) return;
      if (message.error) finish(Object.assign(new Error(`${method}: ${message.error.message ?? JSON.stringify(message.error)}`), { code: message.error.code, data: message.error.data }));
      else finish(undefined, message.result);
    });
  });
}
