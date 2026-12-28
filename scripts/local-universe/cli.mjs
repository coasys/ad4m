#!/usr/bin/env node
// `pnpm local <command>`: starts, stops and shows the local universe. The services are in stack.mjs.
import { existsSync, rmSync } from 'node:fs';
import path from 'node:path';
import readline from 'node:readline/promises';

import { USAGE, UsageError, parseArgs, skippedServices } from './args.mjs';
import { MailStore } from './mail.mjs';
import { defaultStateDir, isRunning, readState, startUniverse, statusOf, stopFromState } from './stack.mjs';

const stateDir = defaultStateDir();

function table(rows, header) {
  const all = [header, ...rows];
  const widths = header.map((_, i) => Math.max(...all.map((row) => String(row[i]).length)));
  return all.map((row) => row.map((cell, i) => String(cell).padEnd(widths[i])).join('  ').trimEnd()).join('\n');
}

const rowsOf = (services) => services.map((s) => [s.name, s.url, s.state ?? 'running', s.log]);

async function up({ flags, ports }) {
  const existing = readState(stateDir);
  if (existing && isRunning(existing)) {
    throw new Error(`A local universe already runs (state folder ${stateDir}). Run \`pnpm local down\` first, or \`pnpm local status\`.`);
  }
  if (existing) {
    console.log('A crashed universe left its state; stopping what remains of it.');
    await stopFromState(existing);
  }
  const captcha = flags['no-captcha'] ? 'off' : flags.turnstile ? 'turnstile' : 'local';
  const universe = await startUniverse({
    stateDir,
    captcha,
    holochain: Boolean(flags.holochain),
    executor: Boolean(flags.executor),
    executorPort: flags['executor-port'],
    identityServices: flags['identity-services'],
    hostingIndex: flags['hosting-index'],
    skip: skippedServices(flags),
    ports,
  });
  const services = await statusOf(universe.state);
  console.log(`\n${table(rowsOf(services), ['SERVICE', 'URL', 'STATE', 'LOG'])}\n`);
  console.log(`Captcha: ${captcha}.   Mail: ${universe.services.mail.url}   (pnpm local mail)`);
  console.log(`Identity page: ${universe.services['identity-site'].url}/email`);
  if (universe.services.executor) {
    console.log(`Executor: ${universe.services.executor.url}  (admin credential in ${path.join(stateDir, 'secrets.json')})`);
  } else {
    console.log(
      `\nStart an executor on this universe:\n  source ${path.join(stateDir, 'env')} && AD4M_ADMIN_CREDENTIAL=<credential> ad4m-executor run --universe local --enable-multi-user true`,
    );
  }
  console.log('\nStop everything with `pnpm local down`.');
}

async function down() {
  const state = readState(stateDir);
  if (!state) return console.log('No local universe runs.');
  const held = await stopFromState(state);
  if (held.length) {
    console.log(`Stopped, but these ports are still held:\n${held.map((h) => `  ${h.port} (${h.name}) by ${h.owner ?? 'an unknown process'}`).join('\n')}\nThe state record is kept: stop that process, then run \`pnpm local down\` again.`);
    process.exitCode = 1;
    return;
  }
  console.log(`Stopped ${state.services.length} services. Their ports are free.`);
}

async function status({ flags }) {
  const state = readState(stateDir);
  if (!state) {
    if (flags.json) console.log(JSON.stringify({ running: false, stateDir, services: [] }, null, 2));
    else console.log('No local universe runs. Start it with `pnpm local up`.');
    process.exitCode = 1;
    return;
  }
  const services = await statusOf(state);
  const ok = services.every((s) => s.state === 'running');
  if (flags.json) {
    console.log(JSON.stringify({ running: isRunning(state), healthy: ok, startedAt: state.startedAt, stateDir: state.stateDir, captcha: state.captcha, services }, null, 2));
  } else {
    console.log(table(rowsOf(services), ['SERVICE', 'URL', 'STATE', 'LOG']));
  }
  if (!ok) process.exitCode = 1;
}

function mail({ flags }) {
  const dir = path.join(stateDir, 'mail', 'messages');
  if (!existsSync(dir)) throw new Error(`No mailbox at ${dir}. Run \`pnpm local up\` first.`);
  const messages = new MailStore(dir).list({ to: flags.to }).slice(0, flags.limit ?? 5);
  if (flags.json) return console.log(JSON.stringify(messages, null, 2));
  if (!messages.length) return console.log('No mail yet.');
  for (const m of messages) {
    console.log(`${m.receivedAt}  to ${m.to}  ${m.subject}`);
    console.log(`  code: ${m.code ?? '(none)'}`);
  }
}

async function reset({ flags }) {
  const refuseWhileRunning = () => {
    const state = readState(stateDir); // throws on an unreadable record: its processes may still run
    if (state && isRunning(state)) throw new Error('The local universe runs. Run `pnpm local down` first.');
  };
  refuseWhileRunning();
  if (!existsSync(stateDir)) return console.log(`Nothing to reset: ${stateDir} does not exist.`);
  if (!flags.yes) {
    const rl = readline.createInterface({ input: process.stdin, output: process.stdout });
    const answer = await rl.question(`Delete ${stateDir}? Keys, identities and mail of the local universe go with it. [y/N] `);
    rl.close();
    if (!/^y(es)?$/i.test(answer.trim())) return console.log('Nothing deleted.');
    // A universe may have started while the question waited.
    refuseWhileRunning();
  }
  rmSync(stateDir, { recursive: true, force: true });
  console.log(`Deleted ${stateDir}.`);
}

const commands = { up, down, status, mail, reset, help: () => console.log(USAGE) };

try {
  const args = parseArgs(process.argv.slice(2));
  await commands[args.command](args);
} catch (error) {
  if (error instanceof UsageError) console.error(`${error.message}\n\n${USAGE}`);
  else console.error(error.message);
  process.exitCode = 2;
}
