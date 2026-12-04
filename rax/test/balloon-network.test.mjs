// A real server and three independent WebSockets: shooter, second seat, late observer.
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
  const end = Date.now() + 6500;
  while (Date.now() < end) {
    const result = check();
    if (result) return result;
    await delay(10);
  }
  assert.fail('Timed out waiting for shared stage state');
}

test('two seats see one rope, one pop and the same replacement as a late joiner', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-balloon-wire-'));
  const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => [] });
  const clients = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    async function connect(watch = false) {
      const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?protocol=${PROTOCOL}&room=${STAGE}&watch=${Number(watch)}`);
      clients.push(ws);
      const frames = new Map();
      let seat;
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type === 'welcome') seat = msg.seat;
        if (msg.type === 'snapshot') frames.set(msg.tick, msg);
      });
      await until(() => seat !== undefined && frames.size);
      return { ws, frames, seat };
    }
    const one = await connect(), two = await connect();
    assert.notEqual(one.seat, two.seat);
    const match = app.rooms.get(STAGE).match;
    await until(() => match.phase === 'playing' && match.balloons.balls.length);
    const b = match.balloons.balls[0];
    const before = await until(() => [...two.frames.values()].find(f => f.balloons?.some(x => x.id === b.id && x.r > 0.3) && one.frames.has(f.tick)));
    assert.deepEqual(one.frames.get(before.tick).balloons, before.balloons);
    assert(before.balloons[0].rope.length > 2);
    assert.equal(match.waves, false);
    // The second client catches the string. The first can see its passenger.
    await until(() => b.r > 0.65);
    const knot = b.rope[3], rider = match.seats[two.seat].player;
    Object.assign(rider, { x: knot.x, y: Math.max(1.7, knot.y - 0.15), z: knot.z, vx: 0, vy: 0, vz: 0 });
    two.ws.send(JSON.stringify({ type: 'input', commands: [{ seq: 1, fwd: 0, right: 0, buttons: 1, yaw: 0, pitch: 0 }] }));
    const aboard = await until(() => [...one.frames.values()].find(f => f.players[two.seat]?.balloon === b.id && two.frames.has(f.tick)));
    assert.deepEqual(aboard.players[two.seat], two.frames.get(aboard.tick).players[two.seat]);
    // A hanging rider stretches the skin; both clients receive its signed shape.
    const stretched = await until(() => [...one.frames.values()].find(f =>
      f.balloons?.some(x => x.id === b.id && x.squash < -0.004) && two.frames.has(f.tick)));
    assert.deepEqual(stretched.balloons, two.frames.get(stretched.tick).balloons);
    // Put the shooter within walkover reach, then fire an ordinary input packet.
    const gun = match.items.get('house-gun-stage');
    const player = match.seats[one.seat].player;
    Object.assign(player, { x: gun.x, z: gun.z, vx: 0, vz: 0 });
    await until(() => gun.holder === one.seat);
    const p = match.seats[one.seat].player;
    const dx = b.x-p.x, dz = b.z-p.z;
    one.ws.send(JSON.stringify({ type:'input', commands:[{ seq:1, fwd:0, right:0, buttons:0, yaw:Math.atan2(dx,dz)*180/Math.PI, pitch:Math.atan2(b.y-p.y,Math.hypot(dx,dz))*180/Math.PI, use:true, sight:{x:b.x,y:b.y,z:b.z} }] }));
    const popped = await until(() => [...two.frames.values()].find(f => f.events.some(e => e.type === 'balloonpop' && e.balloon === b.id && e.attacker === one.seat) && one.frames.has(f.tick)));
    assert.deepEqual(popped.events, one.frames.get(popped.tick).events);
    assert(!popped.balloons.some(x => x.id === b.id));
    assert(!popped.players[two.seat].balloon);
    const late = await connect(true);
    const after = await until(() => [...late.frames.values()].find(f => f.balloons?.some(x => x.id > b.id) && one.frames.has(f.tick) && two.frames.has(f.tick)));
    assert.deepEqual(after.balloons, one.frames.get(after.tick).balloons);
    assert.deepEqual(after.balloons, two.frames.get(after.tick).balloons);
  } finally {
    for (const ws of clients) ws.terminate();
    await app.close();
    await rm(dir, { recursive: true, force: true });
  }
});

test('a piloted drone boosts through a balloon and the other seat sees the pop and refill', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-drone-balloon-wire-'));
  const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => [] });
  const clients = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    async function joinAs(watch) {
      const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?protocol=${PROTOCOL}&room=${STAGE}&watch=${Number(watch)}`);
      clients.push(ws);
      const frames = [];
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type === 'snapshot') frames.push(msg);
      });
      await until(() => frames.length);
      return { ws, frames };
    }
    const body = await joinAs(false), drone = await joinAs(true);
    const grown = await until(() => drone.frames.at(-1)?.balloons?.find(b => b.r > 0.65));
    async function fly(client) {
      for (const offset of [-3.6, -2.4, -1.2, 0]) {
        const b = drone.frames.at(-1).balloons.find(b => b.id === grown.id);
        if (!b) break;
        client.ws.send(JSON.stringify({type: 'look', flight: 'boost', x: b.x + offset, y: b.y, z: b.z, yaw: 0}));
        await delay(105);
      }
    }
    await fly(body);  // a body never has a drone collider
    assert(drone.frames.at(-1).balloons.some(b => b.id === grown.id));
    await fly(drone);
    const popped = f => f.events.find(e => e.type === 'balloonpop' && e.balloon === grown.id);
    const event = await until(() => body.frames.map(popped).find(Boolean));
    assert.deepEqual(await until(() => drone.frames.map(popped).find(Boolean)), event);
    assert.equal(event.attacker, -1);
    const refill = await until(() => body.frames.at(-1).balloons.find(b => b.id > grown.id));
    assert(await until(() => drone.frames.at(-1).balloons.some(b => b.id === refill.id)));
  } finally {
    for (const ws of clients) ws.terminate();
    await app.close();
    await rm(dir, { recursive: true, force: true });
  }
});
