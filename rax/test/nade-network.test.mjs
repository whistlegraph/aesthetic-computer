import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

async function until(check) {
  const end = Date.now() + 5500;
  while (Date.now() < end) {
    const result = check();
    if (result) return result;
    await delay(10);
  }
  assert.fail('Timed out waiting for the nade table');
}

test('the thrower, watcher and late arrival see the same burst and replenishment', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-nade-wire-'));
  const app = createRaxServer({ guests:true, stateDir:dir, listHandles:async () => [] });
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    async function connect(watch) {
      const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?protocol=' + PROTOCOL + '&room=' + STAGE + '&watch=' + Number(watch));
      sockets.push(ws);
      const peer = { ws, frames:new Map() };
      ws.on('message', data => {
        const msg = JSON.parse(data);
        if (msg.type === 'welcome') peer.seat = msg.seat;
        if (msg.type === 'snapshot') peer.frames.set(msg.tick, msg);
      });
      await until(() => peer.seat !== undefined && peer.frames.size);
      return peer;
    }
    const player = await connect(false), watcher = await connect(true);
    const match = app.rooms.get(STAGE).match, item = match.items.get('house-nade-smoke'), body = match.seats[player.seat].player;
    Object.assign(body, { x:item.x, z:item.z+1.4, vx:0, vz:0 });
    const use = (seq, yaw, pitch) => player.ws.send(JSON.stringify({ type:'input', commands:[{seq,yaw,pitch,use:true,fwd:0,right:0,buttons:0}] }));
    use(1, 180, -25);
    await until(() => item.holder === player.seat && [...watcher.frames.values()].some(s => s.items.some(i => i.id === item.id && i.holder === player.seat)));
    use(2, 0, 8);
    const seen = await until(() => [...watcher.frames.values()].find(s => s.events.some(e => e.type === 'nade' && e.item === item.id) && player.frames.has(s.tick)));
    const effect = seen.nadeEffects[0];
    assert.deepEqual(player.frames.get(seen.tick).nadeEffects, [effect]);
    assert.equal(effect.effect, 'smoke');
    assert.ok(['x', 'y', 'z'].every(axis => Number.isFinite(effect.wind[axis])), 'release wind is part of the shared burst');
    await until(() => [...watcher.frames.keys()].some(tick => tick >= effect.start + 6));
    const late = await connect(true);
    const shared = await until(() => [...late.frames.values()].find(s => s.tick > effect.start && s.nadeEffects?.length && watcher.frames.has(s.tick)));
    assert.deepEqual(shared.nadeEffects, watcher.frames.get(shared.tick).nadeEffects);
    assert(shared.tick > effect.start);
    const restored = await until(() => [...late.frames.values()].find(s => s.tick > effect.start && s.items.some(i => i.id === item.id && i.y === item.shelf && !i.away) && watcher.frames.has(s.tick) && player.frames.has(s.tick)));
    for (const peer of [watcher, player]) assert.deepEqual(peer.frames.get(restored.tick).items, restored.items);
  } finally {
    for (const ws of sockets) ws.terminate();
    await app.close();
    await rm(dir, { recursive:true, force:true });
  }
});
