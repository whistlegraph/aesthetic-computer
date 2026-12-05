import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';
import { TRAMPOLINE as mat, trampolineHeight } from '../trampoline.mjs';

async function until(fn) {
  const end = Date.now() + 5000;
  while (Date.now() < end) {
    const value = fn();
    if (value) return value;
    await delay(10);
  }
  assert.fail('Shared trampoline state did not arrive');
}

test('connected players and a late observer see the same loaded bed and the same rider rebound', async (t) => {
  const app = createRaxServer({ guests: true, listHandles: async () => [] }),
    sockets = [];
  t.after(async () => {
    for (const ws of sockets) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const join = async (watch = false) => {
    const ws = new WebSocket(
      `ws://127.0.0.1:${app.server.address().port}/play?protocol=${PROTOCOL}&room=${STAGE}&watch=${Number(watch)}`,
    );
    const frames = new Map();
    sockets.push(ws);
    let seat;
    ws.on('message', (data) => {
      const m = JSON.parse(data);
      if (m.type === 'welcome') seat = m.seat;
      if (m.type === 'snapshot') frames.set(m.tick, m);
    });
    await until(() => seat !== undefined && frames.size);
    return { ws, frames, seat };
  };
  const a = await join(),
    b = await join(),
    m = app.rooms.get(STAGE).match;
  await until(() => m.phase === 'playing');
  for (const [peer, dx] of [
    [a, -0.3],
    [b, 0.3],
  ])
    Object.assign(m.seats[peer.seat].player, {
      x: mat.x + dx,
      z: mat.z,
      y: 1.7 + mat.height,
      vx: 0,
      vy: 0,
      vz: 0,
      onGround: true,
    });
  const loaded = await until(() =>
    [...a.frames.values()].find(
      (f) =>
        f.players[a.seat]?.trampoline &&
        f.players[b.seat]?.trampoline &&
        trampolineHeight(f.trampoline, mat.x, mat.z) < mat.height - 0.1 &&
        b.frames.has(f.tick),
    ),
  );
  assert.deepEqual(loaded.trampoline, b.frames.get(loaded.tick).trampoline);
  const late = await join(true);
  const joined = await until(() =>
    [...late.frames.values()].find((f) => a.frames.has(f.tick) && b.frames.has(f.tick) && f.trampoline?.length),
  );
  assert.deepEqual(joined.trampoline, a.frames.get(joined.tick).trampoline);
  assert.deepEqual(joined.trampoline, b.frames.get(joined.tick).trampoline);
  a.ws.send(
    JSON.stringify({ type: 'input', commands: [{ seq: 1, buttons: 1, fwd: 0, right: 0, yaw: 0, pitch: 0 }] }),
  );
  const origin = await until(() => m.seats[a.seat].player.trampoline?.origin);
  m.seats[a.seat].link = {rtt:180, jitter:14};
  const target = origin + 13;
  // Missing input packets while A is held must not release. Receive the real
  // up edge after the green band, with its measured timestamp inside it.
  await until(() => m.tick >= target + 7);
  a.ws.send(JSON.stringify({type:'input',commands:[{seq:2,buttons:0,matReleaseTick:target,
    fwd:0,right:0,yaw:0,pitch:0}]}));
  const up = await until(() => [...late.frames.values()].find(f =>
    f.players[a.seat]?.trampolineBeat?.result === 'good' && a.frames.has(f.tick) && b.frames.has(f.tick)));
  assert.deepEqual(up.players[a.seat], a.frames.get(up.tick).players[a.seat]);
  assert.deepEqual(up.players[a.seat], b.frames.get(up.tick).players[a.seat]);
  assert.deepEqual(up.trampoline, a.frames.get(up.tick).trampoline);
  m.setStageScheme('flying-heads');
  await until(() =>
    [...late.frames.values()].some((f) => f.stageScheme === 'flying-heads' && f.trampoline === undefined),
  );
  m.setStageScheme('practice');
  await until(() =>
    [...late.frames.values()].some(
      (f) => f.tick > up.tick && f.stageScheme === 'practice' && f.trampoline?.length === 0,
    ),
  );
});
