// 🛸 The agent lane on a real server: an agent dials /agent with its token,
// its person's signed-in tab is asked, says yes, and answers a call.
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

const ACCOUNTS = { 'amy-token': { sub: 'auth0|amy', handle: 'amy' }, 'bo-token': { sub: 'auth0|bo', handle: 'bo' } };

test('an agent flies its own signed-in tab, and only after the tab says yes', async () => {
  const app = createRaxServer({
    verifyIdentity: async (token) => {
      if (ACCOUNTS[token]) return ACCOUNTS[token];
      throw Error('not authenticated');
    },
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const port = app.server.address().port;
  const wait = async (f, what = 'something') => {
    for (let i = 0; i < 300; i++) {
      const found = f();
      if (found) return found;
      await delay(10);
    }
    throw Error(`timed out waiting for ${what}`);
  };
  const open = async (url, options) => {
    const ws = new WebSocket(url, options), messages = [];
    ws.on('message', (raw) => messages.push(JSON.parse(raw)));
    await once(ws, 'open');
    return { ws, messages, said: (type) => messages.findLast((m) => m.type === type) };
  };
  const signIn = async (token) => {
    const tab = await open(`ws://127.0.0.1:${port}/play?room=lane&protocol=${PROTOCOL}&account=1`);
    await wait(() => tab.said('welcome'), 'welcome');
    tab.ws.send(JSON.stringify({ type: 'identity' }));
    tab.ws.send(JSON.stringify({ type: 'account', accessToken: token }));
    await wait(() => tab.messages.some((m) => m.type === 'role' && m.seat >= 0), 'a seat');
    return tab;
  };
  const agentAt = `ws://127.0.0.1:${port}/agent`;
  const tabs = [];
  try {
    // A page (it has an Origin) may not dial the lane at all.
    const page = new WebSocket(agentAt, { origin: 'https://rax.ac' });
    const refused = await new Promise((done) => { page.on('unexpected-response', (_, res) => done(res.statusCode)); page.on('error', () => done('error')); });
    assert.equal(refused, 403);

    const amy = await signIn('amy-token'), bo = await signIn('bo-token');
    tabs.push(amy, bo);
    const agent = await open(agentAt);
    await wait(() => agent.said('lane:welcome'), 'the welcome');
    agent.ws.send(JSON.stringify({ type: 'lane:hello', token: 'amy-token', name: 'Aesel on test' }));
    const ask = await wait(() => amy.said('agent-ask'), "amy's tab being asked");
    assert.equal(ask.name, 'Aesel on test');
    await wait(() => agent.said('lane:asking'), 'asking');
    assert.equal(bo.said('agent-ask'), undefined, "bo's tab is never asked");

    // Nothing passes before the yes.
    agent.ws.send(JSON.stringify({ type: 'lane:do', id: 1, verb: 'jump' }));
    assert.equal((await wait(() => agent.said('lane:done'), 'a refusal')).result.error, 'not flying yet');

    amy.ws.send(JSON.stringify({ type: 'agent-answer', ask: ask.ask, yes: true }));
    assert.deepEqual(await wait(() => agent.said('lane:flying'), 'flying'), { type: 'lane:flying', handle: 'amy' });
    agent.ws.send(JSON.stringify({ type: 'lane:do', id: 2, verb: 'state' }));
    const call = await wait(() => amy.said('agent-do'), 'the call at the tab');
    assert.equal(call.verb, 'state');
    amy.ws.send(JSON.stringify({ type: 'agent-done', id: call.id, result: { ok: true, room: 'lane' } }));
    const done = await wait(() => agent.messages.find((m) => m.type === 'lane:done' && m.id === 2), 'the answer');
    assert.deepEqual(done.result, { ok: true, room: 'lane' });

    // The tab closing ends the lane.
    amy.ws.close();
    assert.equal((await wait(() => agent.said('lane:ended'), 'the end')).reason, 'the tab closed');
  } finally {
    for (const t of tabs) try { t.ws.close(); } catch {}
    await app.close();
  }
});
