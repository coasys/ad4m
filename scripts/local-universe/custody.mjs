// The desktop's custody service, driven headless: the real `ad4m-custody` sidecar (JSON lines on stdin and
// stdout, the custody credential as the first stdin line). It holds a person's master key in its own folder,
// reaches the person's executor on the custody channel and walks the first run's screens.
//
// The email check opens a page in the system browser. A script has none, so an `xdg-open` of its own, first
// on PATH, writes the address down, and `answerEmailPage` does what the identity site's page does for the person.
import { spawn } from 'node:child_process';
import { chmodSync, existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import readline from 'node:readline';

import { stopGroup, until } from './processes.mjs';

/** Rejects with `what` when `promise` takes longer than `ms`. */
function within(promise, ms, what) {
  let timer;
  const limit = new Promise((_, reject) => {
    timer = setTimeout(() => reject(new Error(`${what} took longer than ${Math.round(ms / 1000)} s`)), ms);
  });
  return Promise.race([promise, limit]).finally(() => clearTimeout(timer));
}

export class Custody {
  /**
   * `binary`: the `ad4m-custody` program. `executorPort`: the executor with its custody channel open.
   * `credential`: the custody credential the executor was started with. `universe` defaults to `local`.
   * `dir` (optional): the custody folder; kept after `stop()` when given.
   */
  constructor({ binary, executorPort, credential, universe = 'local', dir }) {
    this.ownsDir = !dir;
    this.dir = dir ?? mkdtempSync(path.join(os.tmpdir(), 'local-universe-custody-'));
    mkdirSync(this.dir, { recursive: true, mode: 0o700 });
    this.opened = path.join(this.dir, 'opened-urls');
    this.answers = new Map();
    this.nextId = 1;
    this.stderr = [];
    const bin = path.join(this.dir, 'bin');
    mkdirSync(bin, { recursive: true });
    const openedArg = `'${this.opened.replaceAll("'", `'\\''`)}'`;
    writeFileSync(path.join(bin, 'xdg-open'), `#!/bin/sh\nprintf '%s\\n' "$1" >> ${openedArg}\n`, { mode: 0o755 });
    chmodSync(path.join(bin, 'xdg-open'), 0o755);
    this.child = spawn(binary, ['--executor-port', String(executorPort), '--universe', universe, '--custody-dir', this.dir], {
      stdio: ['pipe', 'pipe', 'pipe'],
      detached: true,
      env: {
        ...process.env,
        // With no Secret Service the vault is a file in the custody folder: no prompt, no key left in a keyring.
        DBUS_SESSION_BUS_ADDRESS: 'unix:path=/nonexistent',
        PATH: `${bin}${path.delimiter}${process.env.PATH ?? ''}`,
      },
    });
    this.child.stderr.on('data', (chunk) => this.stderr.push(String(chunk)));
    // A custody that ended answers nothing more: fail every call at once, with what it said.
    this.ended = null;
    const end = (reason) => {
      this.ended ??= reason;
      for (const answer of this.answers.values()) answer({ error: `the custody process ${this.ended}: ${this.stderr.join('').slice(-800).trim()}` });
      this.answers.clear();
    };
    this.child.on('exit', (code, signal) => end(signal ? `killed by ${signal}` : `exited with code ${code}`));
    // A binary that cannot start (not executable, missing) emits `error` instead of `exit`; so does a broken stdin.
    this.child.on('error', (error) => end(`failed to start: ${error.message}`));
    this.child.stdin.on('error', (error) => end(`stdin failed: ${error.message}`));
    this.child.stdin.write(`${credential}\n`);
    readline.createInterface({ input: this.child.stdout }).on('line', (line) => {
      try {
        const answer = JSON.parse(line);
        this.answers.get(answer.id)?.(answer);
        this.answers.delete(answer.id);
      } catch {
        this.stderr.push(`not JSON: ${line}\n`);
      }
    });
  }

  /** One call; resolves with its `result`, rejects with its `error`. */
  async call(method, params = {}, ms = 120_000) {
    const id = this.nextId++;
    if (this.ended) throw new Error(`custody ${method}: the custody process ${this.ended}: ${this.stderr.join('').slice(-800).trim()}`);
    const answer = new Promise((resolve) => this.answers.set(id, resolve));
    this.child.stdin.write(`${JSON.stringify({ id, method, params })}\n`);
    const done = await within(answer, ms, `custody ${method}`);
    if (done.error) throw new Error(`custody ${method}: ${JSON.stringify(done.error)}`);
    return done.result;
  }

  failed(answer, screens) {
    return new Error(`the custody step failed on "${answer.screen.screen}" after ${screens.join(' -> ')}: ${JSON.stringify(answer.screen)}\n${this.stderr.join('').slice(-1500)}`);
  }

  /**
   * The first run as the desktop app walks it: a new identity from 12 words, with the email check, until the
   * identity is ready. `codeFor(email)` returns the code of the mail (see `codeFor` of stack.mjs); `captchaFor({did})`
   * returns the captcha answer (`{token, nonce}`) when the services run a captcha (see `localCaptcha` of stack.mjs).
   * It walks the screens the custody shows: the browser page (`check-email-in-browser`) or the in-app email steps
   * (`enter-email`, `enter-email-code`, which cannot pass a captcha: it throws when `captchaFor` is set).
   * Returns `{did, keyId, words, screens}`.
   */
  async createIdentity({ email, servicesUrl, codeFor, captchaFor, passphrase = 'local-universe-passphrase' }) {
    let words = [];
    const screens = [];
    // The executor answers its port before its API is ready; custody says so until it is.
    let answer = await until(
      'the executor behind custody to be ready',
      async () => {
        const first = await this.call('start', { step: { kind: 'create' } });
        if (first.screen.screen === 'failed' && /still starting/.test(String(first.screen.message))) return null;
        return first;
      },
      { timeout: 120_000, interval: 500 },
    );
    for (let guard = 0; guard < 20; guard++) {
      const screen = answer.screen;
      screens.push(screen.screen);
      let input;
      switch (screen.screen) {
        case 'show-words':
          words = screen.words;
          input = { kind: 'words-written' };
          break;
        case 'confirm-words':
          input = { kind: 'words', answers: screen.positions.map((position) => words[position - 1]) };
          break;
        case 'check-email-in-browser': {
          // The window holds this call until the page is answered. A failure of either ends the step at once.
          const held = this.call('step', { input: { kind: 'wait-email-check' } });
          const page = this.answerEmailPage({ email, servicesUrl, codeFor, captchaFor });
          try {
            [answer] = await Promise.all([held, page]);
          } catch (error) {
            void this.call('cancel').catch(() => undefined);
            await held.catch(() => undefined);
            throw error;
          }
          if (answer.outcome === 'failed') throw this.failed(answer, screens);
          continue;
        }
        case 'enter-email':
          // The in-app email step sends no captcha token, so a services captcha refuses it.
          if (captchaFor) {
            throw new Error('This custody checks the email in its own window (screen "enter-email"). That step sends no captcha token, so it cannot pass a captcha: start the universe with --no-captcha (e2e: --captcha off), or use a custody that opens the email page in the browser.');
          }
          input = { kind: 'email', email };
          break;
        case 'enter-email-code':
          input = { kind: 'email-code', code: await codeFor(email) };
          break;
        case 'set-passphrase':
          input = { kind: 'passphrase', passphrase, confirm: passphrase };
          break;
        case 'identity-ready':
          return { did: screen.did, keyId: screen.keyId, words, screens };
        default:
          throw new Error(`the custody service showed "${screen.screen}": ${JSON.stringify(screen)}`);
      }
      answer = await this.call('step', { input });
      if (answer.outcome === 'failed') throw this.failed(answer, screens);
    }
    throw new Error(`the first run did not end in 20 screens: ${screens.join(' -> ')}`);
  }

  /**
   * Does what the identity site's page does for the person: reads the address custody opened (`did`, `state`,
   * `return`), has the services mail a code to `email`, trades the code for the one-use token and sends the
   * token to `return`, where custody listens. Custody must open `<servicesUrl>/email`, nothing else.
   */
  async answerEmailPage({ email, servicesUrl, codeFor, captchaFor }) {
    const opened = await until('custody to open the email page', () => {
      if (!existsSync(this.opened)) return null;
      return readFileSync(this.opened, 'utf8').split('\n').filter(Boolean).at(-1);
    });
    const page = new URL(opened);
    const expected = new URL('email', servicesUrl.endsWith('/') ? servicesUrl : `${servicesUrl}/`);
    if (page.origin !== expected.origin || page.pathname !== expected.pathname) {
      throw new Error(`custody opened ${page.origin}${page.pathname}, not the email page ${expected.href}`);
    }
    const did = page.searchParams.get('did');
    const state = page.searchParams.get('state');
    const back = page.searchParams.get('return');
    if (!did || !state || !back) throw new Error(`the email page address is missing a part: ${page.search}`);
    const post = (route, body) =>
      fetch(`${servicesUrl}/api/vouch/${route}`, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify(body) });
    // `captchaFor({did})` answers `{token, nonce}` when the services ask for a captcha.
    const captcha = captchaFor ? await captchaFor({ did }) : undefined;
    const started = await post('email/start', { email, did, ...(captcha ? { captcha } : {}) });
    if (started.status !== 202) throw new Error(`email/start answered ${started.status}`);
    const verified = await post('email/verify', { email, did, code: await codeFor(email) });
    if (verified.status !== 200) throw new Error(`email/verify answered ${verified.status}`);
    const { token } = await verified.json();
    const returned = new URL(back);
    returned.searchParams.set('state', state);
    returned.searchParams.set('token', token);
    const sent = await fetch(returned);
    if (!sent.ok) throw new Error(`custody answered the page with ${sent.status}`);
  }

  async stop() {
    this.child.stdin.end();
    await stopGroup(this.child.pid, 5_000).catch(() => undefined);
    if (this.ownsDir) rmSync(this.dir, { recursive: true, force: true });
  }
}
