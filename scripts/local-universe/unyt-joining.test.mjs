// The joining service stand-in answers the contract the identity services' Worker calls (`src/unyt/joining.ts`):
// the request it sends, the answers it reads, and the refusals of the joining service's delegated verification.
import assert from 'node:assert/strict';
import { randomBytes } from 'node:crypto';
import { after, before, test } from 'node:test';

import { createJoiningServer, isAgentKey, joinRefusal, MAX_VERIFICATION_AGE_MS, MAX_VERIFICATION_LEAD_MS } from './unyt-joining.mjs';

const PARTNER = 'coasys-test';
const API_KEY = 'test-partner-key-not-a-real-one';
const NOW = Date.parse('2027-01-01T12:00:00.000Z');

/** A Holochain AgentPubKey: `u` + base64url of `84 20 24`, 32 key bytes and 4 location bytes. */
const agentKey = () => `u${Buffer.concat([Buffer.from([0x84, 0x20, 0x24]), randomBytes(36)]).toString('base64url')}`;

/** The body the Worker's `joinAgent` posts. */
const workerBody = (agent, { email = 'ada@example.test', partnerId = PARTNER, verifiedAt = new Date(NOW).toISOString(), attested = { email } } = {}) => ({
  agent_key: agent,
  claims: { email },
  delegated_verification: { partner_id: partnerId, verified_at: verifiedAt, verification_method: 'coasys_id_vouch', reference_id: 'did:scid:coasys:1:zTest', attested_claims: attested },
});

const provisions = [];
const lines = [];
let failNext = false;
let server;
let base;

before(async () => {
  server = createJoiningServer({
    partnerId: PARTNER,
    apiKey: API_KEY,
    now: () => NOW,
    log: (line) => lines.push(line),
    provision: async (agent) => {
      if (failNext) {
        failNext = false;
        throw new Error('the signer is gone');
      }
      provisions.push(agent);
      return { roles: { alliance: { membrane_proof: `proof-of-${agent}`, dna_modifiers: { network_seed: 'seed-a' } } }, network_config: { bootstrap_url: 'http://127.0.0.1:1' } };
    },
  });
  await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
  // The Worker appends `/v1` to JOINING_SERVICE_URL.
  base = `http://127.0.0.1:${server.address().port}/v1`;
});

after(() => new Promise((resolve) => server.close(resolve)));

/** `joinAgent` of the Worker: its headers, its body. */
const join = (body, key = API_KEY) =>
  fetch(`${base}/join`, { method: 'POST', headers: { 'Content-Type': 'application/json', ...(key === null ? {} : { 'X-Partner-Api-Key': key }) }, body: JSON.stringify(body) });
/** `fetchProvision` of the Worker: no credential. */
const provisionOf = (session) => fetch(`${base}/join/${encodeURIComponent(session)}/provision`);

test('a join as the Worker sends it is ready, and its provision is the one made for its agent key', async () => {
  const agent = agentKey();
  const answer = await join(workerBody(agent));
  assert.equal(answer.status, 200);
  const joined = await answer.json();
  assert.equal(joined.status, 'ready');
  assert.equal(typeof joined.session, 'string');
  const provision = await provisionOf(joined.session);
  assert.equal(provision.status, 200);
  const body = await provision.json();
  assert.equal(body.roles.alliance.membrane_proof, `proof-of-${agent}`);
  assert.equal(body.network_config.bootstrap_url, 'http://127.0.0.1:1');
  assert.equal(provisions.at(-1), agent);
  assert.deepEqual(server.joins.at(-1), { agentKey: agent, session: joined.session, partnerId: PARTNER, verificationMethod: 'coasys_id_vouch', referenceId: 'did:scid:coasys:1:zTest' });
});

test('the log names the agent and the session, never the API key or the email', async () => {
  const agent = agentKey();
  await join(workerBody(agent, { email: 'secret-person@example.test' }));
  await join(workerBody(agentKey()), 'wrong-key');
  const text = lines.join('\n');
  assert.match(text, new RegExp(`join agent=${agent} partner=${PARTNER} .*session=\\w+ -> 200 ready`));
  assert.ok(!text.includes(API_KEY));
  assert.ok(!text.includes('wrong-key'));
  assert.ok(!text.includes('example.test'));
});

test('a join without the partner key, or with another one, is 401 invalid_api_key and makes no provision', async () => {
  const count = provisions.length;
  for (const key of [null, 'wrong-key', `${API_KEY}x`]) {
    const answer = await join(workerBody(agentKey()), key);
    assert.equal(answer.status, 401);
    assert.equal((await answer.json()).error.code, 'invalid_api_key');
  }
  assert.equal(provisions.length, count);
});

test('a join of another partner is 403 partner_mismatch', async () => {
  const answer = await join(workerBody(agentKey(), { partnerId: 'someone-else' }));
  assert.equal(answer.status, 403);
  assert.equal((await answer.json()).error.code, 'partner_mismatch');
});

test('attested claims that differ from the claims are 400 claims_mismatch', async () => {
  for (const attested of [{ email: 'other@example.test' }, { email: 'ada@example.test', name: 'Ada' }, {}]) {
    const answer = await join(workerBody(agentKey(), { attested }));
    assert.equal(answer.status, 400);
    assert.equal((await answer.json()).error.code, 'claims_mismatch');
  }
});

test('a verification older than 24 hours or more than 5 minutes ahead is refused, one within is taken', async () => {
  const at = (ms) => new Date(NOW + ms).toISOString();
  for (const verifiedAt of [at(-MAX_VERIFICATION_AGE_MS - 1000), at(MAX_VERIFICATION_LEAD_MS + 1000)]) {
    const answer = await join(workerBody(agentKey(), { verifiedAt }));
    assert.equal(answer.status, 400);
    assert.equal((await answer.json()).error.code, 'verification_expired');
  }
  for (const verifiedAt of [at(-MAX_VERIFICATION_AGE_MS + 1000), at(MAX_VERIFICATION_LEAD_MS - 1000)]) {
    assert.equal((await join(workerBody(agentKey(), { verifiedAt }))).status, 200);
  }
  const answer = await join(workerBody(agentKey(), { verifiedAt: 'yesterday' }));
  assert.equal(answer.status, 400);
  assert.equal((await answer.json()).error.code, 'invalid_request');
});

test('an agent key that has joined is 409 agent_already_joined, the code the Worker maps to agent-already-joined', async () => {
  const agent = agentKey();
  assert.equal((await join(workerBody(agent))).status, 200);
  const again = await join(workerBody(agent));
  assert.equal(again.status, 409);
  assert.equal((await again.json()).error.code, 'agent_already_joined');
});

test('a body that is not a join is 400', async () => {
  for (const body of [[], { ...workerBody(agentKey()), agent_key: 'uhCAknotakey' }, { ...workerBody(agentKey()), claims: {} }, { agent_key: agentKey(), claims: { email: 'a@b.test' } }]) {
    const answer = await join(body);
    assert.equal(answer.status, 400, JSON.stringify(body));
    assert.ok(['invalid_request', 'invalid_agent_key'].includes((await answer.json()).error.code));
  }
  const text = await fetch(`${base}/join`, { method: 'POST', headers: { 'X-Partner-Api-Key': API_KEY }, body: '{' });
  assert.equal(text.status, 400);
});

test('a provision that cannot be made fails the join, and the key may join again', async () => {
  const agent = agentKey();
  failNext = true;
  const failed = await join(workerBody(agent));
  assert.equal(failed.status, 500);
  assert.equal((await failed.json()).error.code, 'provision_failed');
  assert.equal((await join(workerBody(agent))).status, 200);
});

test('an unknown session has no provision', async () => {
  const answer = await provisionOf('no-such-session');
  assert.equal(answer.status, 404);
  assert.equal((await answer.json()).error.code, 'session_not_found');
  assert.equal((await fetch(`${base}/elsewhere`)).status, 404);
});

test('joinRefusal and isAgentKey on their own', () => {
  assert.equal(joinRefusal(workerBody(agentKey()), { partnerId: PARTNER, now: NOW }), null);
  assert.equal(joinRefusal(null, { partnerId: PARTNER, now: NOW }).code, 'invalid_request');
  assert.equal(isAgentKey(agentKey()), true);
  assert.equal(isAgentKey(`u${Buffer.concat([Buffer.from([0x84, 0x2d, 0x24]), randomBytes(36)]).toString('base64url')}`), false);
  assert.throws(() => createJoiningServer({ partnerId: PARTNER, apiKey: '', provision: () => ({}) }), /API key/);
});
