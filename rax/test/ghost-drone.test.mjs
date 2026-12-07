// 👻 A drone is drawn only where a screen is looking on (2026-12-06, @jeffrey:
// "sometimes when we rejoin rooms like a guest drone is there maybe its a
// broken thing or like a ghost"). An FF1's page before it is judged, and a
// browser's older wire that nobody is on, are not told to the room.
import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

const wait = async (test, ms = 3000) => {
  for (const end = Date.now() + ms; Date.now() < end; await delay(20)) if (test()) return;
  assert.fail('waited too long');
};
const serve = async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-ghost-'));
  const app = createRaxServer({ guests: false, oneRoom: true, stateDir: dir, listHandles: async () => ['jeffrey', 'oskie'],
    verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  t.after(async () => { await app.close(); await rm(dir, { recursive: true, force: true }); });
  const base = `ws://127.0.0.1:${app.server.address().port}/play?`;
  // A screen: signed in with `token` as its handle, or a guest; `identity` is what its page says of itself.
  const join_ = async (token, identity = {}) => {
    const ws = new WebSocket(base + new URLSearchParams({ room: 'origin', protocol: PROTOCOL, stay: '1', ...(token ? { account: '1' } : {}) }));
    const c = { ws, drones: [], told: [], closed: null, owner: null, say: (m) => ws.readyState === WebSocket.OPEN && ws.send(JSON.stringify(m)) };
    ws.on('message', (raw) => {
      const m = JSON.parse(raw);
      if (m.type === 'beyond') { c.drones = (m.drones || []).map((d) => d[1]); c.told.push(...c.drones); }
      if (m.type === 'identity') c.owner = m;
    });
    ws.on('close', (code) => { c.closed = code; });
    ws.on('error', () => {});
    await once(ws, 'open');
    c.say({ type: 'identity', ...identity });
    if (token) c.say({ type: 'account', accessToken: token });
    t.after(() => ws.terminate());
    return c;
  };
  const looking = (c, x = 3) => { const timer = setInterval(() => c.say({ type: 'look', x, y: 5, z: 3, yaw: 0, pitch: 0 }), 200); t.after(() => clearInterval(timer)); return timer; };
  return { app, join: join_, looking };
};

test("an FF1's unseen second page is never told to the room as a guest's drone", async (t) => {
  const { join, looking } = await serve(t);
  const watcher = await join('oskie');
  const tv = await join('jeffrey', { surface: 'ff1', where: 'top' });
  await delay(300);
  const shadow = await join(null, { surface: 'ff1', where: 'top' });
  looking(shadow);
  await wait(() => shadow.closed !== null, 8000);
  assert.equal(shadow.closed, 4005, 'it is sent away');
  await delay(300);
  assert.deepEqual(watcher.told, [], 'and nobody was told of a drone meanwhile');
  assert.deepEqual(tv.told, []);
});

test('an FF1 page signed out is a drone once it has been judged, and another guest at once', async (t) => {
  const { join, looking } = await serve(t);
  const watcher = await join('oskie');
  const tv = await join(null, { surface: 'ff1', where: 'top' });
  looking(tv);
  await delay(1500);
  assert.deepEqual(watcher.told, [], 'a TV that may yet take up its sign-in is not a drone');
  const guest = await join(null);
  looking(guest, -3);
  await wait(() => watcher.drones.length === 1, 2000);
  await wait(() => watcher.drones.length === 2, 5000);
});

test("a browser that comes back on a new wire is not left beside its old one's drone", async (t) => {
  const { app, join, looking } = await serve(t);
  const watcher = await join('oskie');
  const old = await join(null);
  await wait(() => old.owner?.token);
  const timer = looking(old);
  await wait(() => watcher.drones.length === 1);
  // The page drops off the network: nothing more is heard on its wire, and no close.
  clearInterval(timer);
  old.ws._socket.pause();
  const again = await join(null, { token: old.owner.token });
  looking(again);
  await wait(() => again.owner);
  assert.equal(again.owner.owner, old.owner.owner, 'the same browser');
  const sessions = () => [...app.rooms.get('origin').sessions.values()].filter((m) => m.owner === old.owner.owner).length;
  await wait(() => sessions() === 1, 2500); // (a second and a half, not the heartbeat's ten to twenty)
  await wait(() => watcher.drones.length === 1, 500); // one drone of that name
  // Two live pages of one browser both answer, and both stay.
  const tab = await join(null, { token: old.owner.token });
  await delay(2000);
  assert.equal(sessions(), 2);
  assert.equal(again.closed, null);
  assert.equal(tab.closed, null);
});
