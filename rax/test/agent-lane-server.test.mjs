// 🛸 The agent lane on a real server: an agent dials /agent with its token,
// its own signed-in tab connects automatically and answers a call.
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

const ACCOUNTS = { 'amy-token': { sub: 'auth0|amy', handle: 'amy' }, 'bo-token': { sub: 'auth0|bo', handle: 'bo' } };

test('an agent connects to its own signed-in tab without a prompt', async () => {
  const app = createRaxServer({
    sayFetch: async () => ({ ok: false }),
    keeper: 'amy',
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
    const linked = await wait(() => amy.said('agent-flying'), 'automatic connection');
    assert.equal(linked.name, 'Aesel on test');
    assert.equal(amy.said('agent-ask'), undefined);
    assert.equal(bo.said('agent-flying'), undefined);
    assert.equal(agent.said('lane:asking'), undefined);
    assert.deepEqual(await wait(() => agent.said('lane:flying'), 'flying'), { type: 'lane:flying', handle: 'amy' });
    agent.ws.send(JSON.stringify({ type: 'lane:do', id: 2, verb: 'state' }));
    const call = await wait(() => amy.said('agent-do'), 'the call at the tab');
    assert.equal(call.verb, 'state');
    amy.ws.send(JSON.stringify({ type: 'agent-done', id: call.id, result: { ok: true, room: 'lane' } }));
    const done = await wait(() => agent.messages.find((m) => m.type === 'lane:done' && m.id === 2), 'the answer');
    assert.deepEqual(done.result, { ok: true, room: 'lane' });

    // A second connection takes addressed requests without controlling a tab.
    const loop = await open(agentAt);
    tabs.push(loop);
    await wait(() => loop.said('lane:welcome'));
    loop.ws.send(JSON.stringify({ type: 'lane:missions', token: 'amy-token' }));
    await wait(() => loop.said('lane:listening'));
    bo.ws.send(JSON.stringify({ type: 'say', handle: 'amy', text: 'aesel spoof' }));
    await wait(() => bo.said('said')?.name === 'Aesel', 'private refusal');
    assert.equal(amy.messages.some(m => m.text === 'aesel spoof'),false);
    assert.equal(loop.said('lane:mission'), undefined);
    amy.ws.send(JSON.stringify({ type: 'say', text: 'aesel check the frame rate' }));
    const ask = await wait(() => loop.said('lane:mission'), 'addressed chat');
    assert.equal(ask.task, 'check the frame rate');
    const update = {
      type: 'lane:tickets', machine: 'desk', agent: 'codex', waiting: 0,
      tickets: [{ id: 'rax-' + ask.id, status: 'working', tokens: 49, helpers: 1, prompt: 'private', summary: 'fake' }],
    };
    agent.ws.send(JSON.stringify(update)); // A flying lane cannot post board updates.
    loop.ws.send(JSON.stringify({ ...update, machine: 'bad\nname' }));
    loop.ws.send(JSON.stringify(update));
    const early = await wait(() => amy.said('aesel-board'), 'Aesel board');
    assert.equal(early.board.asks[0].summary, undefined);
    loop.ws.send(JSON.stringify({ type: 'lane:ack', id: ask.id, ok: true }));
    await wait(() => amy.said('said')?.name === 'Aesel', 'private receipt');
    assert.equal(amy.said('said').text, 'Ask ' + ask.id.slice(0, 6) + ' queued');
    assert.equal(bo.said('said').text, 'Aesel workers unavailable');
    const status = amy.said('aesel-board');
    assert.deepEqual(status.board.asks, [{ id: ask.id.slice(0, 6), status: 'working', tokens: 49, helpers: 1,
      summary: 'check the frame rate' }]);
    assert.equal(amy.messages.filter(m => m.type === 'aesel-board').length, 2);
    assert.equal(bo.said('aesel-board'), undefined);
    loop.ws.close();
    await wait(() => amy.said('aesel-board')?.board === null, 'strip cleared');
    assert.equal(bo.said('aesel-board'), undefined);

    // The tab closing ends the lane.
    amy.ws.close();
    assert.equal((await wait(() => agent.said('lane:ended'), 'the end')).reason, 'the tab closed');
  } finally {
    for (const t of tabs) try { t.ws.close(); } catch {}
    await app.close();
  }
});
