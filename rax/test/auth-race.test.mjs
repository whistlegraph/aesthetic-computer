// 🔐 Signing in when the check is slow or fails at first: the page is seated in the end, and is told what is going on meanwhile.
import assert from 'node:assert/strict';
import test from 'node:test';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

const room = async (t, verifyIdentity) => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-auth-'));
  const app = createRaxServer({ stateDir: dir, listHandles: async () => ['walker'], verifyIdentity });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  t.after(async () => { await app.close(); await rm(dir, { recursive: true, force: true }); });
  const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?` + new URLSearchParams({ room: 'lobby', protocol: PROTOCOL, account: '1', stay: '1' }));
  const seen = [];
  ws.on('message', (raw) => { const m = JSON.parse(raw); if (m.type !== 'snapshot' && !m.tick) seen.push(m); });
  await once(ws, 'open');
  t.after(() => ws.close());
  ws.send(JSON.stringify({ type: 'account', accessToken: 'a-token' }));
  const wait = async (f, what, ms = 8000) => { for (const end = Date.now() + ms; Date.now() < end; await delay(25)) if (f()) return; assert.fail(`waited too long for ${what}`); };
  return { seen, wait };
};

test('a sign-in check that fails twice is asked a third time, and the page is seated without ever being shown the gate', async (t) => {
  let asked = 0;
  const { seen, wait } = await room(t, async () => { if (++asked < 3) throw new Error('the keeper is not up yet'); return { handle: 'walker', sub: 'acct-walker' }; });
  await wait(() => seen.some((m) => (m.type === 'role' || m.type === 'welcome') && m.seat >= 0), 'a seat');
  assert.equal(asked, 3);
  assert.ok(!seen.some((m) => m.type === 'gate'), 'never told it has no account');
  assert.ok(!seen.some((m) => m.type === 'auth' && m.state === 'failed'));
});

test('a sign-in check that fails every time is said to have failed, and only then is the gate shown', async (t) => {
  let asked = 0;
  const { seen, wait } = await room(t, async () => { asked++; throw new Error('no'); });
  await wait(() => seen.some((m) => m.type === 'auth' && m.state === 'failed'), 'the word that it failed');
  assert.equal(asked, 3);
  await wait(() => seen.some((m) => m.type === 'gate'), 'the gate');
  assert.ok(seen.findIndex((m) => m.type === 'auth') < seen.findIndex((m) => m.type === 'gate'), 'the failure is said before the gate');
  assert.ok(!seen.some((m) => (m.type === 'role' || m.type === 'welcome') && m.seat >= 0));
});
