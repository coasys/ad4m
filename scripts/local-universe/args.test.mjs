import assert from 'node:assert/strict';
import { test } from 'node:test';

import { UsageError, parseArgs, parsePort, parsePortMove, skippedServices } from './args.mjs';

test('no command shows help', () => {
  assert.equal(parseArgs([]).command, 'help');
  assert.equal(parseArgs(['--help']).command, 'help');
});

test('up takes switches, values and port moves', () => {
  const { command, flags, ports } = parseArgs(['up', '--holochain', '--executor', '--identity-services=/x/y', '--port', 'store=18080', '--executor-port', '12001']);
  assert.equal(command, 'up');
  assert.deepEqual(flags, { holochain: true, executor: true, 'identity-services': '/x/y', 'executor-port': 12001 });
  assert.deepEqual(ports, { store: 18080 });
});

test('mail takes a limit that is a whole number above 0', () => {
  assert.equal(parseArgs(['mail', '--limit', '3', '--to', 'a@b.c', '--json']).flags.limit, 3);
  assert.throws(() => parseArgs(['mail', '--limit', '0']), UsageError);
  assert.throws(() => parseArgs(['mail', '--limit', 'x']), UsageError);
});

test('errors are usage errors', () => {
  assert.throws(() => parseArgs(['launch']), UsageError);
  assert.throws(() => parseArgs(['down', '--json']), /no flag --json/);
  assert.throws(() => parseArgs(['up', '--identity-services']), /needs a value/);
  assert.throws(() => parseArgs(['up', '--identity-services', '--executor']), /needs a value/);
  assert.throws(() => parseArgs(['up', '--holochain=1']), /takes no value/);
  assert.throws(() => parseArgs(['up', 'extra']), /Unexpected argument/);
});

test('only the movable ports move, and to a real port', () => {
  assert.deepEqual(parseArgs(['up', '--port', 'link-server=13456', '--port', 'store=18080']).ports, { 'link-server': 13456, store: 18080 });
  assert.deepEqual(parsePortMove('gateway=18787'), { gateway: 18787 });
  assert.throws(() => parseArgs(['up', '--port', 'identity-services=1234']), /fixed by universes.json/);
  assert.throws(() => parseArgs(['up', '--port', 'store=70000']), UsageError);
  assert.throws(() => parseArgs(['up', '--port', 'store']), UsageError);
});

test('--no-captcha and --turnstile exclude each other', () => {
  assert.equal(parseArgs(['up', '--no-captcha']).flags['no-captcha'], true);
  assert.equal(parseArgs(['up', '--turnstile']).flags.turnstile, true);
  assert.throws(() => parseArgs(['up', '--no-captcha', '--turnstile']), /only one/);
});

test('parsePort', () => {
  assert.equal(parsePort('8080'), 8080);
  for (const bad of ['0', '65536', '-1', '80.5', 'abc', '', undefined]) assert.throws(() => parsePort(bad), UsageError);
});

test('the --no-<service> switches name the services that are left out', () => {
  assert.deepEqual(skippedServices(parseArgs(['up']).flags), []);
  assert.deepEqual(skippedServices(parseArgs(['up', '--no-gateway', '--no-link-server']).flags), ['link-server', 'gateway']);
  // The hosting index is gone: its flags are unknown.
  assert.throws(() => parseArgs(['up', '--no-hosting-index']), /no flag --no-hosting-index/);
});
