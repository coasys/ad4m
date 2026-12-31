// The local mailbox. The identity services run with their log mail sender (the only one that the
// captcha test keys and `CAPTCHA=off` allow), which writes every mail, code included, to the
// Worker's log. The catcher reads that log (and the hosting index's, which logs its codes the same
// way), keeps each mail as a JSON file in the state folder and shows them on a loopback page.
import { createHash } from 'node:crypto';
import { closeSync, existsSync, mkdirSync, openSync, readFileSync, readSync, readdirSync, statSync, writeFileSync } from 'node:fs';
import http from 'node:http';
import path from 'node:path';
import { StringDecoder } from 'node:string_decoder';

/** The first 6-digit number in `text`, or null. */
export function extractCode(text) {
  return /(?<![\d])(\d{6})(?![\d])/.exec(String(text ?? ''))?.[1] ?? null;
}

/**
 * A mail from one line of a service log, or null. Two shapes are known:
 * the identity services' log sender (`{"msg":"email (log sender, not delivered)","to":…,"subject":…,"text":…}`) and the
 * hosting index's (`[EMAIL] SMTP not configured, would send verification email to <address> with code <code>`).
 */
export function parseMailLine(line) {
  const json = line.indexOf('{"');
  if (json >= 0 && line.includes('email (log sender')) {
    try {
      const mail = JSON.parse(line.slice(json));
      if (typeof mail.to === 'string' && typeof mail.text === 'string') {
        return { from: 'identity-services', to: mail.to, subject: String(mail.subject ?? ''), text: mail.text };
      }
    } catch {
      return null;
    }
  }
  const index = /\[EMAIL\] SMTP not configured, would send verification email to (\S+) with code (\d{6})/.exec(line);
  if (index) {
    return { from: 'hosting-index', to: index[1], subject: 'ADAM Hosting verification', text: `Your verification code is ${index[2]}.` };
  }
  return null;
}

/** Messages as files in a folder: one JSON file per mail, named by a sortable id. */
export class MailStore {
  constructor(dir) {
    this.dir = dir;
    mkdirSync(dir, { recursive: true });
  }

  /** Stores a mail and returns it. `key` makes the id stable: the same key stores the same mail once. */
  add({ from = 'unknown', to, subject = '', text = '' }, key) {
    const recipient = Array.isArray(to) ? to[0] : to;
    if (typeof recipient !== 'string' || !recipient) throw new Error('A mail needs a "to" address.');
    const hash = createHash('sha256').update(key).digest('hex').slice(0, 10);
    const receivedAt = Date.now();
    const id = `${String(receivedAt).padStart(15, '0')}-${hash}`;
    const existing = this.list().find((m) => m.key === hash);
    if (existing) return existing;
    const message = { id, key: hash, receivedAt: new Date(receivedAt).toISOString(), from, to: recipient, subject, text: String(text), code: extractCode(text) };
    writeFileSync(path.join(this.dir, `${id}.json`), JSON.stringify(message, null, 2), { mode: 0o600 });
    return message;
  }

  /** The messages, newest first; only those to `to` (compared in lower case) when it is given. */
  list({ to } = {}) {
    const files = readdirSync(this.dir).filter((f) => f.endsWith('.json')).sort().reverse();
    const messages = files.map((f) => JSON.parse(readFileSync(path.join(this.dir, f), 'utf8')));
    return to ? messages.filter((m) => m.to.toLowerCase() === to.toLowerCase()) : messages;
  }
}

/**
 * Follows log files and hands each new complete line to `onLine`. Files that do not exist yet are
 * waited for. Returns `stop()`. Reading starts at the start of each file, so a restart reads the
 * log again; `MailStore.add` with a stable key keeps that from storing a mail twice.
 */
export function tailFiles(files, onLine, intervalMs = 200) {
  const offsets = new Map(files.map((f) => [f, 0]));
  const partial = new Map(files.map((f) => [f, '']));
  // One decoder per file: a character cut by the end of one read is finished by the next.
  const decoders = new Map(files.map((f) => [f, new StringDecoder('utf8')]));
  const poll = () => {
    for (const file of files) {
      if (!existsSync(file)) continue;
      const size = statSync(file).size;
      let offset = offsets.get(file);
      if (size < offset) {
        offset = 0;
        partial.set(file, '');
        decoders.set(file, new StringDecoder('utf8'));
      }
      if (size === offset) continue;
      const fd = openSync(file, 'r');
      try {
        const buffer = Buffer.alloc(size - offset);
        readSync(fd, buffer, 0, buffer.length, offset);
        offsets.set(file, size);
        const text = partial.get(file) + decoders.get(file).write(buffer);
        const lines = text.split('\n');
        partial.set(file, lines.pop());
        for (const line of lines) onLine(line, file);
      } finally {
        closeSync(fd);
      }
    }
  };
  poll();
  const timer = setInterval(poll, intervalMs);
  return () => clearInterval(timer);
}

const escapeHtml = (text) => String(text).replace(/[&<>"']/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c]);

/** The HTML page of the mailbox. */
export function renderMailbox(messages) {
  const rows = messages
    .map(
      (m) => `<article><h2>${escapeHtml(m.subject || '(no subject)')}</h2>
<p>To <b>${escapeHtml(m.to)}</b> from ${escapeHtml(m.from)} at ${escapeHtml(m.receivedAt)}${m.code ? ` &mdash; code <code class="code">${escapeHtml(m.code)}</code>` : ''}</p>
<pre>${escapeHtml(m.text)}</pre></article>`,
    )
    .join('\n');
  return `<!doctype html><html lang="en"><head><meta charset="utf-8"><meta http-equiv="refresh" content="3"><title>Local mailbox</title>
<style>body{font:15px system-ui;margin:2rem auto;max-width:44rem;padding:0 1rem}article{border:1px solid #ccc;border-radius:8px;padding:.5rem 1rem;margin:1rem 0}pre{white-space:pre-wrap}.code{font-size:1.4em}</style></head>
<body><h1>Local mailbox</h1><p>${messages.length} message(s), newest first. Nothing here leaves this computer.</p>
${rows || '<p>No mail yet.</p>'}</body></html>`;
}

/**
 * The catcher's HTTP server (not yet listening).
 * `GET /` is the page; `GET /messages[?to=]` the JSON; `GET /health` answers `ok`.
 */
export function createMailServer(store) {
  return http.createServer((request, response) => {
    const send = (status, body, type = 'application/json') => {
      response.writeHead(status, { 'content-type': type, 'cache-control': 'no-store' });
      response.end(typeof body === 'string' ? body : JSON.stringify(body));
    };
    // A request target no URL parser takes (`http://[`) gets a 400 instead of ending the server.
    if (!URL.canParse(request.url ?? '/', 'http://127.0.0.1')) return send(400, 'Bad request', 'text/plain');
    const url = new URL(request.url ?? '/', 'http://127.0.0.1');
    try {
      if (request.method === 'GET' && url.pathname === '/health') return send(200, 'ok', 'text/plain');
      if (request.method === 'GET' && url.pathname === '/') return send(200, renderMailbox(store.list()), 'text/html; charset=utf-8');
      if (request.method === 'GET' && url.pathname === '/messages') return send(200, store.list({ to: url.searchParams.get('to') ?? undefined }));
      send(404, { error: 'not found' });
    } catch (error) {
      send(500, { error: String(error.message) });
    }
  });
}
