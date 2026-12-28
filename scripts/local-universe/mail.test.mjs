import assert from 'node:assert/strict';
import { appendFileSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import net from 'node:net';
import os from 'node:os';
import path from 'node:path';
import { test } from 'node:test';

import { MailStore, createMailServer, extractCode, parseMailLine, renderMailbox, tailFiles } from './mail.mjs';

const tmp = () => mkdtempSync(path.join(os.tmpdir(), 'lu-mail-test-'));
const LOG_LINE = JSON.stringify({ msg: 'email (log sender, not delivered)', to: 'A@Example.test', subject: 'Your code', text: 'Your code is 123456. It expires soon.' });

test('extractCode finds a 6-digit code and nothing longer', () => {
  assert.equal(extractCode('code 590669.'), '590669');
  assert.equal(extractCode('number 1234567'), null);
  assert.equal(extractCode(undefined), null);
});

test('parseMailLine reads both log shapes and ignores the rest', () => {
  const identity = parseMailLine(`12:00 ${LOG_LINE}`);
  assert.equal(identity.to, 'A@Example.test');
  assert.equal(extractCode(identity.text), '123456');
  const index = parseMailLine('[EMAIL] SMTP not configured, would send verification email to b@x.test with code 654321');
  assert.deepEqual([index.to, extractCode(index.text)], ['b@x.test', '654321']);
  assert.equal(parseMailLine('plain log line'), null);
  assert.equal(parseMailLine('{"msg":"email (log sender" broken'), null);
});

test('MailStore stores, lists newest first, filters by address and stores one key once', () => {
  const dir = tmp();
  try {
    const store = new MailStore(path.join(dir, 'm'));
    const first = store.add({ to: 'a@x.test', text: 'code 111111' }, 'k1');
    assert.equal(first.code, '111111');
    assert.equal(store.add({ to: 'a@x.test', text: 'code 111111' }, 'k1').id, first.id);
    store.add({ to: 'B@x.test', text: 'code 222222' }, 'k2');
    assert.equal(store.list().length, 2);
    assert.equal(store.list({ to: 'b@X.test' })[0].code, '222222');
    assert.throws(() => store.add({ text: 'x' }), /needs a "to"/);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('renderMailbox escapes HTML', () => {
  const html = renderMailbox([{ receivedAt: 'now', from: 'f', to: '<b>x</b>', subject: 's', text: '<script>1</script>', code: null }]);
  assert.ok(!html.includes('<script>1'));
  assert.ok(!html.includes('<b>x</b>'));
});

test('tailFiles hands over lines that appear, also in a file that does not exist yet', async () => {
  const dir = tmp();
  const file = path.join(dir, 'worker.log');
  const seen = [];
  let wake;
  const got = new Promise((resolve) => (wake = resolve));
  const stop = tailFiles([file], (line) => {
    seen.push(line);
    if (seen.length === 2) wake();
  }, 20);
  try {
    writeFileSync(file, 'one\ntw');
    appendFileSync(file, 'o\n');
    await got;
    assert.deepEqual(seen, ['one', 'two']);
  } finally {
    stop();
    rmSync(dir, { recursive: true, force: true });
  }
});

/** Sends one request line as is (no URL check on this side) and resolves with the raw answer. */
function rawRequest(port, requestLine) {
  return new Promise((resolve, reject) => {
    const socket = net.connect(port, '127.0.0.1', () => socket.end(`${requestLine}\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n`));
    let answer = '';
    socket.on('data', (chunk) => (answer += chunk));
    socket.on('end', () => resolve(answer));
    socket.on('error', reject);
  });
}

test('the mail server serves the page and the JSON', async () => {
  const dir = tmp();
  const store = new MailStore(path.join(dir, 'm'));
  const server = createMailServer(store);
  await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
  const base = `http://127.0.0.1:${server.address().port}`;
  try {
    assert.equal(await (await fetch(`${base}/health`)).text(), 'ok');
    store.add({ to: 'c@x.test', subject: 's', text: 'code 333333' }, 'k3');
    assert.equal((await (await fetch(`${base}/messages?to=c@x.test`)).json())[0].code, '333333');
    assert.equal((await (await fetch(`${base}/messages?to=other@x.test`)).json()).length, 0);
    assert.match(await (await fetch(`${base}/`)).text(), /333333/);
    assert.equal((await fetch(`${base}/messages`, { method: 'POST', body: '{}' })).status, 404);
    assert.equal((await fetch(`${base}/nope`)).status, 404);
    assert.match(await rawRequest(server.address().port, 'GET http://[ HTTP/1.1'), /^HTTP\/1\.1 400/);
    assert.equal((await fetch(`${base}/health`)).status, 200, 'the server lives on');
  } finally {
    server.closeAllConnections();
    await new Promise((resolve) => server.close(resolve));
    rmSync(dir, { recursive: true, force: true });
  }
});

test('tailFiles keeps a UTF-8 character that two reads split', async () => {
  const dir = tmp();
  const file = path.join(dir, 'worker.log');
  const seen = [];
  const waiting = [];
  const next = (count) => new Promise((resolve) => waiting.push({ count, resolve }));
  const stop = tailFiles([file], (line) => {
    seen.push(line);
    for (const w of waiting) if (seen.length >= w.count) w.resolve();
  }, 20);
  try {
    // The first read ends inside the two bytes of "é"; the line `first` shows that it happened.
    const first = next(1);
    writeFileSync(file, Buffer.concat([Buffer.from('first\ncaf'), Buffer.from([0xc3])]));
    await first;
    const second = next(2);
    appendFileSync(file, Buffer.concat([Buffer.from([0xa9]), Buffer.from('\n')]));
    await second;
    assert.deepEqual(seen, ['first', 'café']);
  } finally {
    stop();
    rmSync(dir, { recursive: true, force: true });
  }
});
