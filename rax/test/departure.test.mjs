import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { setTimeout as delay } from 'node:timers/promises';
import test from 'node:test';
import WebSocket from 'ws';
import { DEPARTURE_MS, departureLabel, departureTrail } from '../departure.mjs';
import { createRaxServer } from '../server.mjs';
import { STAGE, PROTOCOL } from '../world.mjs';

const pause = delay; // Keep polling in real time while the reconnect timer is under test.
async function until(probe) {
  for (let i = 0; i < 300; i++) {
    const result = probe();
    if (result) return result;
    await pause(10);
  }
  assert.fail('Timed out waiting for ' + probe);
}
async function stage(t) {
  const stateDir = await mkdtemp(join(tmpdir(), 'rax-depart-'));
  const app = createRaxServer({ guests: true, oneRoom: true, stateDir, listHandles: async () => [],
    verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }) });
  const clients = [];
  t.after(async () => {
    for (const ws of clients) ws.terminate();
    await app.close();
    await rm(stateDir, {recursive:true,force:true});
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server,'listening');
  async function connect(handle, options = '', room = STAGE) {
    const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port +
      '/play?room=' + room + '&protocol=' + PROTOCOL + (handle ? '&account=1' : '') + options);
    clients.push(ws);
    const exits = [];
    let self;
    ws.on('message', raw => {
      const msg = JSON.parse(raw);
      if (msg.type === 'departure') exits.push(msg);
      if (msg.type === 'presence') self = msg.self;
    });
    await once(ws, 'open');
    if (handle) ws.send(JSON.stringify({type:'account', accessToken:handle}));
    await until(() => self && self.handle === handle);
    return { ws, exits, get seat() { return self.seat; } };
  }
  return { connect, rooms: app.rooms };
}

test('the last screen leaves a single public trail at the body, independent of a reused seat', async t => {
  const { connect, rooms } = await stage(t);
  const observer = await connect('reader'), player = await connect('nova');
  const mirror = await connect('nova','&mirror=1');
  const elsewhere = await connect('sun', '', 'arena');
  assert.equal(mirror.seat, -1);
  mirror.ws.close(1000, 'left');
  await once(mirror.ws, 'close');
  const room = rooms.get(STAGE), oldSeat = player.seat;
  Object.assign(room.match.seats[oldSeat].player, {x:-4,z:-3,vx:0,vz:0});
  player.ws.close(1000, 'left');
  const event = await until(() => observer.exits[0]);
  assert.equal(observer.exits.length, 1);
  assert.deepEqual(Object.keys(event).sort(), ['colors','handle','name','oldSeat','room','type','x','y','z']);
  assert.equal(event.handle, 'nova');
  assert.equal(event.room, STAGE);
  assert.equal(event.oldSeat, oldSeat);
  assert.ok(Math.abs(event.x + 4) < .1 && Math.abs(event.z + 3) < .1 && Number.isFinite(event.y));
  const next = await connect('sol');
  assert.equal(next.seat, oldSeat);
  assert.deepEqual(next.exits, []);
  next.ws.close(1000, 'left');
  await until(() => observer.exits.length === 2);
  assert.deepEqual(observer.exits.map(d => d.handle), ['nova','sol']);
  assert.deepEqual(elsewhere.exits, []);
});

test('a quick reconnect cancels a goodbye, and a late viewer misses the subsequent departure', async t => {
  const { connect, rooms } = await stage(t);
  const observer = await connect('reader'), first = await connect('nova');
  const room = rooms.get(STAGE);
  // Keep socket IO real but advance the grace period independently of machine load.
  t.mock.timers.enable({apis:['setTimeout']});
  first.ws.terminate();
  await until(() => room.sessions.size === 1);
  const back = await connect('nova');
  t.mock.timers.tick(1000);
  assert.deepEqual(observer.exits, []);
  back.ws.terminate();
  await until(() => room.sessions.size === 1);
  const late = await connect('late');
  t.mock.timers.tick(1000);
  t.mock.timers.reset();
  await until(() => observer.exits.length);
  assert.deepEqual(observer.exits.map(d => d.handle), ['nova']);
  assert.deepEqual(late.exits, []);
});

test('a parked body launches on quit, and an unnamed player has a guest label', async t => {
  const { connect, rooms } = await stage(t);
  const observer = await connect('reader'), drone = await connect('nova','&drone=1');
  const parked = rooms.get(STAGE).parked.get('nova');
  assert.ok(parked);
  drone.ws.close(1000, 'left');
  assert.equal((await until(() => observer.exits[0])).oldSeat, parked.seat);
  const guest = await connect(null);
  const name = 'guest ' + (guest.seat + 1);
  guest.ws.close(1000, 'left');
  assert.equal((await until(() => observer.exits[1])).name, name);
});

test('the launch rises, the name dissolves, and reduced motion stays still', () => {
  function boxes(age, still = false) {
    const drawn = [];
    departureTrail((...args) => drawn.push(args), age, 0x8822ff, still);
    return drawn;
  }
  assert.ok(boxes(500)[0][1] > boxes(100)[0][1]);
  assert.deepEqual(boxes(100,true), boxes(1600,true));
  assert.equal(departureLabel('@nova', 1600), '@nova');
  assert.notEqual(departureLabel('@nova', 2120), '@nova');
  assert.equal(departureLabel('@nova', 2120, true), '@nova');
  assert.equal(departureLabel('@nova', DEPARTURE_MS), '');
  assert.deepEqual(boxes(DEPARTURE_MS), []);
});
