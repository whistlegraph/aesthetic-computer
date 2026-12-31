// node rax/test/rail-network-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { setTimeout as sleep } from 'node:timers/promises';
import { chromium } from 'playwright';
import { rackFor } from '../armory.mjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({
  guests: true,
  oneRoom: false,
  movementRTC: true,
  listHandles: async () => [],
});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
    args: [
      '--disable-renderer-backgrounding',
      '--disable-background-timer-throttling',
      '--disable-backgrounding-occluded-windows',
    ],
  });
  const base = 'http://127.0.0.1:' + app.server.address().port + '/~lobby?debug';
  const viewport = { width: 480, height: 320 };
  async function connect(watch) {
    const page = await browser.newPage({ viewport }),
      beams = new Map();
    page.on('websocket', (socket) =>
      socket.on('framereceived', ({ payload }) => {
        if (typeof payload !== 'string' || !payload.startsWith('{"type":"snapshot"')) return;
        for (const e of JSON.parse(payload).events) if (e.type === 'shot' && e.beam) beams.set(e.id, e);
      }),
    );
    await page.goto(base + (watch ? '&film' : ''));
    await page.waitForFunction(
      watch
        ? () => window.rax?.state().connected && raxDebug().seat === -1
        : () => window.raxMovement?.().open && window.raxDebug?.().player,
    );
    return { page, beams };
  }
  const shooter = await connect(false),
    actor = shooter.page;
  await actor.evaluate(() => {
    const ordered = WebSocket.prototype.send,
      fast = RTCDataChannel.prototype.send;
    WebSocket.prototype.send = function (data) {
      if (
        window.fastOnly &&
        typeof data === 'string' &&
        data.includes('"type":"input"') &&
        JSON.parse(data).commands.some((c) => c.use)
      )
        return;
      return ordered.call(this, data);
    };
    RTCDataChannel.prototype.send = function (data) {
      if (!window.orderedOnly) return fast.call(this, data);
    };
  });
  const room = await actor.evaluate(() => raxDebug().room),
    match = app.rooms.get(room).match;
  const seat = await actor.evaluate(() => raxDebug().seat);
  const watcher = await connect(true);
  const fixture = rackFor('origin').find((it) => it.rail);
  match.setObjects([...match.tapeObjects.filter((it) => it.id !== fixture.id), fixture]);
  const gun = match.items.get(fixture.id);
  gun.holder = seat;
  Object.assign(match.seats[match.join()].player, { x: 5, z: 5 });
  Object.assign(match.seats[seat].player, { x: 0, z: -3, yaw: 0, pitch: 0 });
  const target = {
    id: 'rail-test-target',
    total: 0,
    box: { xMin: -5, xMax: 5, yMin: 0, yMax: 6, zMin: 2, zMax: 2.5 },
  };
  match.targets.push(target);
  await actor.waitForFunction(
    (id) => raxDebug().holding === id && Math.abs(raxDebug().player.z + 3) < 0.2,
    gun.id,
  );
  const walls = [...match.walls];
  for (const [index, covered] of [true, false].entries()) {
    while (match.tick < gun.ready) await sleep(10);
    match.setWalls(
      covered ? [...walls, { xMin: -6, xMax: 6, yMin: 0, yMax: 6, zMin: 0, zMax: 0.2 }] : walls,
    );
    await actor.evaluate((fast) => {
      window.fastOnly = fast;
      window.orderedOnly = !fast;
      rax.look({ yaw: 0, pitch: 0 });
      rax.use();
    }, covered);
    const end = Date.now() + 6000;
    while (Math.min(shooter.beams.size, watcher.beams.size) <= index && Date.now() < end)
      await sleep(10);
    assert.equal(shooter.beams.size, index + 1);
    assert.equal(watcher.beams.size, index + 1);
    const beam = [...shooter.beams.values()].at(-1);
    assert.deepEqual(beam, [...watcher.beams.values()].at(-1));
    assert.ok(Math.abs(beam.beam.z - (covered ? 0 : 2)) < 0.02, JSON.stringify(beam));
    assert.equal(gun.ammo, 3 - index);
    assert.equal(match.bullets.length, 0);
    assert.equal(target.total > 0, !covered);
  }
  console.log(
    'Player and spectator received identical beams for UDP-only and ordered-only trigger delivery.',
  );
} finally {
  await browser?.close();
  await app.close();
}
