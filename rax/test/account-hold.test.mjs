import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

// A page that says it is signed in is never seated or named as a guest
// while its handle is still being verified, however slow that is.
test('a signed-in page waits for its handle: no guest seat or name first', async () => {
  let release;
  const verified = new Promise((r) => (release = r));
  const app = createRaxServer({
    resolveHandleColors: async () => null,
    verifyIdentity: async (token) => {
      await verified; // A slow network.
      if (token === 'valid-test-token') return { handle: 'test_handle' };
      if (token === 'no-handle-token') return { sub: 'acct-new', handle: '' };
      throw Error('not authenticated');
    },
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = `ws://127.0.0.1:${app.server.address().port}/play?room=hold&protocol=${PROTOCOL}`;
  const wait = async (f) => {
    for (let i = 0; i < 100; i++) {
      if (f()) return;
      await delay(10);
    }
    throw Error('timeout');
  };
  const open = async (url) => {
    const ws = new WebSocket(url), messages = [];
    ws.on('message', (raw) => messages.push(JSON.parse(raw)));
    await once(ws, 'open');
    await wait(() => messages.some((m) => m.type === 'welcome'));
    return { ws, messages };
  };
  const a = await open(`${base}&account=1`), b = await open(`${base}&account=1`);
  try {
    a.ws.send(JSON.stringify({ type: 'identity' }));
    a.ws.send(JSON.stringify({ type: 'account', accessToken: 'valid-test-token' }));
    await delay(150);
    const named = (m) => m.type === 'presence' && (m.self || m.members.length);
    assert.equal(a.messages.find((m) => m.type === 'welcome').seat, -1);
    assert.equal(a.messages.some(named), false, 'nothing is shown of a member still signing in');
    assert.equal(a.messages.some((m) => m.type === 'role'), false);
    release();
    await wait(() => a.messages.some((m) => m.type === 'role' && m.seat >= 0));
    const first = a.messages.find(named);
    assert.equal(first.self.handle, 'test_handle', 'the first name seen is the handle');
    assert.equal(first.self.name, a.messages.find(m => m.type === 'identity').droneName);
    // Nobody signed in after all: no body without a handle. The page is
    // told at once what the seat waits for, and keeps looking on.
    b.ws.send(JSON.stringify({ type: 'identity' }));
    b.ws.send(JSON.stringify({ type: 'account-none' }));
    await wait(() => b.messages.some((m) => m.type === 'gate'));
    assert.equal(b.messages.find((m) => m.type === 'gate').needs, 'account');
    await delay(100);
    assert.equal(b.messages.some((m) => m.type === 'role' && m.seat >= 0), false, 'a visitor with no handle is never seated');
    assert.equal(b.messages.filter((m) => m.type === 'snapshot').at(-1).players.filter(Boolean).length, 1, 'only the handle has a body');
    // A plain visit (no account on the page) is gated from the welcome on.
    const c = await open(base);
    await wait(() => c.messages.some((m) => m.type === 'gate'));
    assert.equal(c.messages.find((m) => m.type === 'welcome').guests, false);
    assert.equal(c.messages.find((m) => m.type === 'gate').needs, 'account');
    // Signed in with no handle yet: the seat waits for the handle.
    c.ws.send(JSON.stringify({ type: 'account', accessToken: 'no-handle-token' }));
    await wait(() => c.messages.some((m) => m.type === 'gate' && m.needs === 'handle'));
    assert.equal(c.messages.some((m) => m.type === 'role' && m.seat >= 0), false);
    c.ws.terminate();
  } finally {
    a.ws.terminate();
    b.ws.terminate();
    await app.close();
  }
});

test('a restart restores the verified palette before the first body or roster update', async (t) => {
  const stateDir = await mkdtemp(join(tmpdir(), 'rax-rejoin-'));
  t.after(() => rm(stateDir, { recursive: true, force: true }));
  const palette = Array.from({length: 5}, (_, b) => ({r: 15, g: 120, b}));
  const fresh = palette.map(c => ({ ...c, g: 90 }));
  const wait = async f => {
    for (let i = 0; i < 150; i++) { if (f()) return; await delay(20); }
    assert.fail('timeout waiting for ' + f);
  };
  for (const restart of [false, true]) {
    let release;
    const pending = new Promise(resolve => { release = resolve; });
    const app = createRaxServer({ stateDir, oneRoom: true, guests: true, listHandles: async () => ['blue'],
      verifyIdentity: async token => token === 'other-token'
        ? { handle: 'other', sub: 'acct-other' }
        : { handle: 'blue', sub: 'acct-blue' },
      resolveHandleColors: handle => handle === 'blue' ? pending : new Promise(() => {}),
    });
    const sockets = [];
    try {
      await app.ready;
      app.server.listen(0, '127.0.0.1');
      await once(app.server, 'listening');
      const open = async flags => {
        const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port +
          '/play?room=origin&protocol=' + PROTOCOL + flags);
        sockets.push(ws);
        const messages = [];
        ws.on('message', raw => messages.push(JSON.parse(raw)));
        await wait(() => messages.some(m => m.type === 'welcome'));
        return { messages, send: data => ws.send(JSON.stringify(data)) };
      };
      const observer = await open('&watch=1');
      const me = await open('&account=1');
      me.send({type: 'identity'});
      me.send({type: 'look', x: 1, y: 2, z: 3, yaw: 0});
      await wait(() => me.messages.some(m => m.type === 'identity'));
      await delay(160);
      assert.ok(!observer.messages.some(m => m.drones?.length || m.members?.length), 'no anonymous drone or guest');
      me.send({type: 'account', accessToken: 'valid-test-token'});
      if (!restart) {
        // A duplicate sign-in must not release the guest hold early.
        me.send({type: 'account', accessToken: 'valid-test-token'});
        await delay(80);
        release(palette);
      }
      await wait(() => me.messages.some(m => m.self?.handle));
      const first = me.messages.find(m => m.self)?.self;
      assert.equal(first.handle, 'blue');
      assert.deepEqual(first.colors, palette);
      await wait(() => observer.messages.some(m => m.members?.length));
      assert.deepEqual(observer.messages.find(m => m.members?.length).members[0].colors, palette);
      if (restart) {
        const other = await open('&account=1');
        other.send({type: 'account', accessToken: 'other-token'});
        await wait(() => other.messages.some(m => m.self?.handle === 'other'));
        assert.equal(other.messages.find(m => m.self).self.colors, null,
          'a stalled lookup neither blocks admission nor borrows another palette');
        release(fresh);
        await wait(() => me.messages.some(m => m.self?.colors?.[0].g === 90));
      }
    } finally {
      release(null);
      for (const ws of sockets) ws.terminate();
      await app.close();
    }
  }
});
