import assert from 'node:assert/strict';
import { test } from 'node:test';

import { headersFor, matches, parseHeaders } from './headers.mjs';

const FILE = `# comment
/*
  X-Frame-Options: DENY
  Cache-Control: no-store

/email
  Content-Security-Policy: default-src 'self'

/email/
  Content-Security-Policy: default-src 'self'

/assets/*
  ! X-Frame-Options
  Cache-Control: public, max-age=60
`;

test('parseHeaders reads rules in order', () => {
  const rules = parseHeaders(FILE);
  assert.deepEqual(rules.map((r) => r.pattern), ['/*', '/email', '/email/', '/assets/*']);
  assert.deepEqual(rules[3].unset, ['x-frame-options']);
});

test('a header named twice in one rule is joined', () => {
  const [rule] = parseHeaders('/a\n  Link: <x>\n  link: <y>\n');
  assert.deepEqual(rule.set, { Link: '<x>, <y>' });
});

test('a header before any path is an error', () => {
  assert.throws(() => parseHeaders('  A: b\n'), /before any path/);
  assert.throws(() => parseHeaders('/a\n  nocolon\n'), /not a header line/);
});

test('matching is exact: /x and /x/ are two paths', () => {
  assert.equal(matches('/email', '/email'), true);
  assert.equal(matches('/email', '/email/'), false);
  assert.equal(matches('/email/', '/email'), false);
  assert.equal(matches('/assets/*', '/assets/a.js'), true);
  assert.equal(matches('/users/:id', '/users/7'), true);
  assert.equal(matches('/users/:id', '/users/7/x'), false);
  assert.equal(matches('/a.b', '/aXb'), false);
});

test('headersFor does not repeat a header when /x and /x/ both list it', () => {
  const rules = parseHeaders(FILE);
  assert.equal(headersFor(rules, '/email')['content-security-policy'], "default-src 'self'");
  assert.equal(headersFor(rules, '/email/')['content-security-policy'], "default-src 'self'");
});

test('later rules add to a shared header and ! removes one', () => {
  const rules = parseHeaders(FILE);
  assert.deepEqual(headersFor(rules, '/other'), { 'x-frame-options': 'DENY', 'cache-control': 'no-store' });
  assert.deepEqual(headersFor(rules, '/assets/a.js'), { 'cache-control': 'no-store, public, max-age=60' });
});
