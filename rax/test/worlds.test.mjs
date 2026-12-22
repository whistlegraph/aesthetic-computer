import './enable-cliffs.mjs';
// 🌐 One world on two hosts: home keeps the plaza, a satellite keeps the
// block east of it. A walk over the line is handed from one to the other
// with a passage the arriving host fetches from the one that gave it.
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, HOME_ROOM, slabOf } from '../world.mjs';
import { partitionKey } from '../partitions.mjs';
import { connectBuilder } from '../aesel.mjs';

const wait = async (f, what = 'it', ms = 4000) => {
  for (const end = Date.now() + ms; Date.now() < end; await delay(10)) if (f()) return;
  assert.fail(`waited too long for ${what}`);
};

async function twoHosts(t, { builderToken, deaths, satelliteRoom = 'e1n0', oneRoom } = {}) {
  const ports = {};
  const fetchPassage = async (host, receipt) => {
    const r = await fetch(`http://127.0.0.1:${ports[host]}/passage?receipt=${encodeURIComponent(receipt)}`);
    return r.ok ? r.json() : null;
  };
  const accounts = { 'walker-token': { handle: 'walker', sub: 'acct-walker' }, 'other-token': { handle: 'other', sub: 'acct-other' } };
  const common = { oneRoom, listHandles: async () => ['walker', 'other'], verifyIdentity: async (token) => { if (accounts[token]) return accounts[token]; throw Error('no'); }, fetchPassage };
  const dirs = [await mkdtemp(join(tmpdir(), 'rax-home-')), await mkdtemp(join(tmpdir(), 'rax-sat-'))];
  const sat = createRaxServer({ ...common, stateDir: dirs[1], onlyRooms: [satelliteRoom], selfHost: 'sat.test', homeHost: 'home.test', linkFrom: ['127.0.0.1'] });
  await sat.ready;
  sat.server.listen(0, '127.0.0.1');
  await once(sat.server, 'listening');
  ports['sat.test'] = sat.server.address().port;
  const home = createRaxServer({ ...common, stateDir: dirs[0], roomHosts: { [satelliteRoom]: 'sat.test' }, selfHost: 'home.test', homeHost: 'home.test', builderToken, deaths,
    linkURL: (host) => `ws://127.0.0.1:${ports[host]}/link` });
  await home.ready;
  home.server.listen(0, '127.0.0.1');
  await once(home.server, 'listening');
  ports['home.test'] = home.server.address().port;
  t.after(async () => { await home.close(); await sat.close(); for (const d of dirs) await rm(d, { recursive: true, force: true }); });
  const connect = async (host, room, token, extra = {}) => {
    const ws = new WebSocket(`ws://127.0.0.1:${ports[host]}/play?` + new URLSearchParams({ room, protocol: PROTOCOL, account: '1', ...extra })), messages = [];
    ws.on('message', (raw) => messages.push(JSON.parse(raw)));
    await once(ws, 'open');
    ws.send(JSON.stringify({ type: 'identity' }));
    ws.send(JSON.stringify({ type: 'account', accessToken: token }));
    t.after(() => ws.close());
    return { ws, messages, say: (m) => ws.send(JSON.stringify(m)) };
  };
  const bodyOf = (app, room, handle) => {
    const r = app.rooms.get(room), m = r && [...r.sessions.values()].find((s) => s.seat >= 0 && s.handle === handle);
    return m ? r.match.seats[m.seat].player : null;
  };
  return { home, sat, ports, connect, bodyOf };
}

test('a walk from the plaza into a block kept on another host, and back', async (t) => {
  const { home, sat, ports, connect, bodyOf } = await twoHosts(t);
  const a = await connect('home.test', 'lobby', 'walker-token', { stay: '1' });
  await wait(() => bodyOf(home, 'lobby', 'walker'), 'a body at home');
  await delay(300);
  Object.assign(bodyOf(home, 'lobby', 'walker'), { x: 8.3, z: 0.4, y: 1.7, yaw: 90, vx: 6 });
  a.say({ type: 'walk', edge: 'east', in: 'lobby' });
  await wait(() => a.messages.some((m) => m.type === 'travel'), 'the travel out');
  const out = a.messages.find((m) => m.type === 'travel');
  assert.equal(out.room, 'e1n0');
  assert.notEqual(out.here, true, 'not moved on the same socket: the room is kept elsewhere');
  assert.match(out.passage, /^home\.test\|/, 'the receipt names the host that gave it');
  assert.equal(home.rooms.has('e1n0'), false, 'home never opened the block');
  // The page opens the block where it is kept, with the passage.
  const b = await connect('sat.test', 'e1n0', 'walker-token', { stay: '1', passage: out.passage });
  await wait(() => { const p = bodyOf(sat, 'e1n0', 'walker'); return p && p.x < -6; }, 'the body over the line on the satellite');
  assert.ok(Math.abs(bodyOf(sat, 'e1n0', 'walker').x + 7.7) < 0.6, `set down just over the line (x ${bodyOf(sat, 'e1n0', 'walker').x.toFixed(2)})`);
  assert.equal((await fetch(`http://127.0.0.1:${ports['home.test']}/passage?receipt=${encodeURIComponent(out.passage)}`)).status, 404, 'a passage is handed over once');
  // And back: the satellite hands the walker home the same way.
  a.ws.close();
  await wait(() => !bodyOf(home, 'lobby', 'walker'), 'the old seat at home to go');
  Object.assign(bodyOf(sat, 'e1n0', 'walker'), { x: -8.3, z: 0.4, yaw: 270, vx: -6 });
  b.say({ type: 'walk', edge: 'west', in: 'e1n0' });
  await wait(() => b.messages.some((m) => m.type === 'travel'), 'the travel back');
  const back = b.messages.find((m) => m.type === 'travel');
  assert.equal(back.room, 'lobby');
  assert.match(back.passage, /^sat\.test\|/);
  await connect('home.test', 'lobby', 'walker-token', { stay: '1', passage: back.passage });
  await wait(() => { const p = bodyOf(home, 'lobby', 'walker'); return p && p.x > 6; }, 'the body back at home');
  { const x = bodyOf(home, 'lobby', 'walker').x; assert.ok(x > 7 && x < 8.6, `set down just inside the plaza, where its walls allow (x ${x.toFixed(2)})`); }
});

test('a passage from another host seats only the account it was given to', async (t) => {
  const { home, sat, connect, bodyOf } = await twoHosts(t);
  const a = await connect('home.test', 'lobby', 'walker-token', { stay: '1' });
  await wait(() => bodyOf(home, 'lobby', 'walker') &&
    [...home.rooms.get('lobby').sessions.values()].some(m => m.handle === 'walker' && m.owner), 'the seated walker and its owner');
  Object.assign(bodyOf(home, 'lobby', 'walker'), { x: 8.3, z: 0, y: 1.7, yaw: 90 });
  a.say({ type: 'walk', edge: 'east', in: 'lobby' });
  await wait(() => a.messages.some((m) => m.type === 'travel'));
  const { passage } = a.messages.find((m) => m.type === 'travel');
  await connect('sat.test', 'e1n0', 'other-token', { stay: '1', passage });
  await delay(600);
  const theirs = bodyOf(sat, 'e1n0', 'other');
  assert.ok(!theirs || theirs.x > -6, 'someone else\'s passage does not set them down at the line');
});

test('a satellite keeps only its own rooms, and home never moves a walker into them on the same socket', async (t) => {
  const { sat } = await twoHosts(t);
  const port = sat.server.address().port;
  const ws = new WebSocket(`ws://127.0.0.1:${port}/play?room=lobby&protocol=${PROTOCOL}`);
  const [code, why] = await once(ws, 'close');
  assert.equal(code, 1008);
  assert.equal(String(why), 'Not kept here');
});

// 🔗 Over the link, each host sees who stands in the other's rooms beside its own.
test('someone in the plaza sees someone in the block kept on the other host, across the seam', async (t) => {
  const { home, sat, connect, bodyOf } = await twoHosts(t);
  const a = await connect('home.test', 'lobby', 'walker-token', { stay: '1' });
  const b = await connect('sat.test', 'e1n0', 'other-token', { stay: '1' });
  await wait(() => bodyOf(home, 'lobby', 'walker') && bodyOf(sat, 'e1n0', 'other'), 'both seated');
  Object.assign(bodyOf(sat, 'e1n0', 'other'), { x: -6, z: 1 });
  Object.assign(bodyOf(home, 'lobby', 'walker'), { x: 6, z: -1 });
  const seen = (msgs, name) => msgs.findLast(m => m.type === 'beyond')?.people.find(p => p[1] === name);
  await wait(() => Math.abs(seen(a.messages, '@other')?.[3] - 10) < 0.3 && Math.abs(seen(b.messages, '@walker')?.[3] + 10) < 0.3, 'both updated positions across the seam');
  const there = seen(a.messages, '@other'), here = seen(b.messages, '@walker');
  assert.ok(Math.abs(there[3] - 10) < 0.3, `from the plaza the other is 16 m east of where they stand there (x ${there[3]})`);
  assert.ok(Math.abs(here[3] + 10) < 0.3, `and the reverse (x ${here[3]})`);
});

for (const linked of [false, true]) {
  test(`the bowl and Foundry keep players, drones and shots local (${linked ? 'two hosts' : 'one host'})`, async t => {
    const foundry = partitionKey('foundry');
    const { home, sat, connect, bodyOf } = await twoHosts(t, { satelliteRoom: foundry, oneRoom: !linked });
    const other = linked ? sat : home, host = linked ? 'sat.test' : 'home.test';
    const origin = await connect('home.test', HOME_ROOM, 'walker-token');
    const field = await connect(host, foundry, 'other-token');
    await wait(() => bodyOf(home, HOME_ROOM, 'walker') && bodyOf(other, foundry, 'other'), 'both players seated');
    const localEye = await connect('home.test', HOME_ROOM, '', { watch: '1' });
    const fieldEye = await connect(host, foundry, '', { watch: '1' });
    const frames = client => client.messages.filter(m => m.type === 'beyond');
    const matches = [home.rooms.get(HOME_ROOM).match, other.rooms.get(foundry).match];
    for (const match of matches) match.takeRound({ x: 0, y: 14, z: 0, vx: 0, vy: 0, vz: 2 });
    const look = () => {
      for (const c of [localEye,fieldEye]) c.say({ type:'look', x:1, y:9, z:2, yaw:0, pitch:0 });
    };
    const timer = setInterval(look, 100);
    t.after(() => clearInterval(timer));
    look();
    await wait(() => [origin,field].every(c => frames(c).filter(f => f.drones.length).length >= 5), 'live local drone updates');
    for (const [client, key] of [[origin,HOME_ROOM], [field,foundry]]) {
      for (const frame of frames(client)) {
        assert.deepEqual(frame.people, []);
        assert.deepEqual(frame.shots ?? [], []);
        assert.ok(frame.drones.every(d => d[8] === key));
      }
    }
    for (const match of matches) assert.equal(match.nearOpponent, false);
    if (linked) {
      // A peer still running the previous build can have a transfer in flight.
      const source = matches[0], target = matches[1], tick = target.tick;
      source.outbound.push({ place:{ to:foundry, x:0, y:0, z:112 },
        x:0, y:14, z:112, vx:2, vy:0, vz:0, by:'@walker', from:{ seat:0 } });
      target.outbound.push({ place:{ to:HOME_ROOM, x:0, y:0, z:-112 },
        x:0, y:14, z:-112, vx:2, vy:0, vz:0, by:'@other', from:{ seat:0 } });
      const before = bodyOf(other, foundry, 'other').score;
      source.credits.push({ from:{ room:foundry, seat:bodyOf(other, foundry, 'other').seat }, by:'@other' });
      await wait(() => target.tick >= tick+15 && !source.outbound.length && !target.outbound.length, 'peers processed the transfers');
      assert.equal(bodyOf(other, foundry, 'other').score, before);
      assert.ok(!target.bullets.some(b => b.from?.room === HOME_ROOM), 'discard a shot from the old boundary');
      assert.ok(!source.bullets.some(b => b.from?.room === foundry), 'discard the return shot');
    }
  });
}

test('placed rooms share moving bodies and rounds in world coordinates across hosts', async (t) => {
  const cliff = partitionKey('dive');
  const { home, sat, connect, bodyOf } = await twoHosts(t, { satelliteRoom: cliff });
  const origin = await connect('home.test', HOME_ROOM, 'walker-token');
  const remote = await connect('sat.test', cliff, 'other-token');
  const arena = await connect('home.test', 'unplaced-test', '', { watch: '1' });
  await wait(() => bodyOf(home, HOME_ROOM, 'walker') && bodyOf(sat, cliff, 'other'), 'both players seated');
  function latest(client) { return client.messages.findLast(m => m.type === 'beyond'); }
  function seen(client, handle) { return latest(client)?.people.find(p => p[1] === handle); }
  const actor = bodyOf(sat, cliff, 'other');
  Object.assign(actor, { x: -2, z: -6, vx: 0, vz: 0 });
  await wait(() => seen(origin, '@other')?.[3] === -66, 'cliff seen from both rooms');
  bodyOf(sat, cliff, 'other').x = 2;
  await wait(() => seen(origin, '@other')?.[3] === -62, 'updated position');
  await wait(() => seen(remote, '@walker'), 'visibility in reverse');
  const match = sat.rooms.get(cliff).match;
  match.takeRound({ x: 0, y: 8, z: 0, vx: 2, vy: 0, vz: 0 });
  await wait(() => latest(origin)?.shots?.some(row => row[1] >= -64 && row[1] <= -62 && row[4] === 2), 'round visible from Origin');
  assert.ok(!seen(arena, '@other') && !seen(arena, '@walker'));
  remote.ws.close();
  await wait(() => !seen(origin, '@other'), 'departed player cleared');
});

for (const [fromCliff, linked] of [[false, true], [true, true], [false, false]]) {
  test(`a player shot from ${fromCliff ? 'Dive' : 'Origin'} hits once across the placed-room boundary (${linked ? 'linked' : 'local'})`, async t => {
    const cliff = partitionKey('dive');
    const { home, sat, connect, bodyOf } = await twoHosts(t, { satelliteRoom: cliff, oneRoom: !linked });
    const cliffServer = linked ? sat : home;
    const a = await connect('home.test', HOME_ROOM, 'walker-token');
    const b = await connect(linked ? 'sat.test' : 'home.test', cliff, 'other-token');
    await wait(() => bodyOf(home, HOME_ROOM, 'walker') && bodyOf(cliffServer, cliff, 'other'), 'both seated');
    const stageBody = () => bodyOf(home, HOME_ROOM, 'walker');
    const cliffBody = () => bodyOf(cliffServer, cliff, 'other');
    // Put both peers on identical elevated decks clear of each region's terrain.
    for (const match of [home.rooms.get(HOME_ROOM).match, cliffServer.rooms.get(cliff).match]) {
      match.setWalls([slabOf(14), {type:'box', platform:true, xMin:-15,xMax:15,zMin:-8,zMax:8,yMin:11.9,yMax:12}]);
    }
    Object.assign(stageBody(), { x: -10, y: 13.7, z: -6, vx: 0, vy: 0, vz: 0 });
    Object.assign(cliffBody(), { x: 0, y: 13.7, z: -6, vx: 0, vy: 0, vz: 0 });
    const source = fromCliff ? cliffServer.rooms.get(cliff) : home.rooms.get(HOME_ROOM);
    const target = fromCliff ? home.rooms.get(HOME_ROOM) : cliffServer.rooms.get(cliff);
    const shooter = fromCliff ? cliffBody : stageBody, victim = fromCliff ? stageBody : cliffBody;
    const placedAt = source.match.tick;
    await wait(() => source.match.tick > placedAt + 60 && shooter().onGround && victim().onGround && source.match.nearOpponent, 'both players grounded and opponent in sight', 8000);
    const pistol = home.store.objects(HOME_ROOM).find(o => o.id === 'house-gun-stage');
    if (fromCliff) source.match.setObjects([...cliffServer.store.objects(cliff), pistol]);
    source.match.items.get(pistol.id).holder = shooter().seat;
    const yaw = fromCliff ? 90 : -90, offset = fromCliff ? 64 : -64;
    (fromCliff ? b : a).say({ type: 'input', in: source.key, commands: [{
      seq: 1, yaw, pitch: 0, fwd: 0, right: 0, buttons: 0, use: true,
      sight: { x: victim().x + offset, y: victim().y - .35, z: victim().z },
    }] });
    await wait(() => source.match.events.some(e => e.type === 'shot'), 'trigger fires');
    await wait(() => victim().gibbed && !victim().alive, 'receiving match records hit', 4500);
    await wait(() => shooter().score === 1, 'credit returns to shooter');
    const deaths = target.match.events.filter(e => e.type === 'gib' && e.kind === 'shot');
    assert.equal(deaths.length, 1);
    assert.equal(source.match.events.filter(e => e.type === 'frag' && e.far).length, 1);
  });
}

test('a link is answered only from the addresses it is told', async (t) => {
  const { ports } = await twoHosts(t);
  const ws = new WebSocket(`ws://127.0.0.1:${ports['sat.test']}/link`, { headers: { 'x-forwarded-for': '6.6.6.6' } });
  const status = await new Promise((done) => { ws.on('unexpected-response', (req, res) => done(res.statusCode)); ws.on('open', () => done('open')); ws.on('error', () => {}); });
  assert.equal(status, 403, 'refused at the door, by the link itself');
});

// 🎯 A shot from the plaza carries over the seam into the block beside, on the other host, and ends someone there.
test('a shot from the plaza carries over the seam into the block kept on the other host, and ends someone there', async (t) => {
  const { home, sat, connect, bodyOf } = await twoHosts(t);
  const a = await connect('home.test', 'lobby', 'walker-token', { stay: '1' });
  const b = await connect('sat.test', 'e1n0', 'other-token', { stay: '1' });
  await wait(() => bodyOf(home, 'lobby', 'walker') && bodyOf(sat, 'e1n0', 'other'), 'both seated');
  const lobby = home.rooms.get('lobby');
  // A pistol in hand, facing east down the open seam, with the target just over it.
  const gunAt = lobby.match.items.get('house-gun-1');
  const seat = [...lobby.sessions.values()].find((m) => m.handle === 'walker').seat;
  Object.assign(gunAt, { holder: seat });
  Object.assign(bodyOf(home, 'lobby', 'walker'), { x: 6.5, z: 0, yaw: 90, pitch: 0, vx: 0, vz: 0 });
  Object.assign(bodyOf(sat, 'e1n0', 'other'), { x: -5.5, z: 0.3, vx: 0, vz: 0 }); // (in line with the round: it leaves from the right hand)
  a.say({ type: 'input', in: 'lobby', commands: [{ seq: 1, yaw: 90, pitch: -3, fwd: 0, right: 0, buttons: 0, use: true }] });
  await wait(() => sat.rooms.get('e1n0').match.events.some((e) => e.type === 'gib' && e.kind === 'shot'), 'the shot to land over the seam', 3000);
  // The kill is the shooter's, back in the plaza on the other host.
  await wait(() => bodyOf(home, 'lobby', 'walker').score === 1, 'the shooter credited at home');
  assert.ok(home.rooms.get('lobby').match.events.some((e) => e.type === 'frag' && e.attacker === seat && e.far));
});

// 🎒 A gun in hand goes over to the other host, and home again over the link when left lying there.
test('a house gun carried into the block on the other host stays in hand, and goes home to the rack when left there', async (t) => {
  const { home, sat, connect, bodyOf } = await twoHosts(t);
  const a = await connect('home.test', 'lobby', 'walker-token', { stay: '1' });
  await wait(() => bodyOf(home, 'lobby', 'walker'), 'a body at home');
  await delay(300);
  const lobby = home.rooms.get('lobby'), seat = [...lobby.sessions.values()].find((m) => m.handle === 'walker').seat;
  Object.assign(lobby.match.items.get('house-gun-1'), { holder: seat });
  Object.assign(bodyOf(home, 'lobby', 'walker'), { x: 8.3, z: 0.4, yaw: 90, vx: 6 });
  a.say({ type: 'walk', edge: 'east', in: 'lobby' });
  await wait(() => a.messages.some((m) => m.type === 'travel'), 'the travel out');
  const { passage } = a.messages.find((m) => m.type === 'travel');
  assert.ok(!home.store.objects('lobby').some((o) => o.id === 'house-gun-1'), 'off the rack while it is away');
  await connect('sat.test', 'e1n0', 'walker-token', { stay: '1', passage });
  await wait(() => sat.rooms.get('e1n0')?.match.items.get('house-gun-1')?.holder >= 0, 'in hand on the other host');
  assert.equal(sat.rooms.get('e1n0').match.items.get('house-gun-1').kind, 'shoot');
  // Dropped there and left: home over the link.
  sat.rooms.get('e1n0').match.items.get('house-gun-1').holder = -1;
  Object.assign(bodyOf(sat, 'e1n0', 'walker'), { x: 5, z: 5 });
  await wait(() => home.store.objects('lobby').some((o) => o.id === 'house-gun-1' && !o.carried), 'back on the rack at home', 20000);
  assert.ok(!sat.store.objects('e1n0').some((o) => o.id === 'house-gun-1'), 'gone from the other host');
});

// ⚽ One ball, home's: a page in the block on the other host sees it roll in the plaza.
test('the ball rolling in the plaza is seen from the block on the other host', async (t) => {
  const { home, sat, connect, bodyOf } = await twoHosts(t);
  await connect('home.test', 'lobby', 'walker-token', { stay: '1' });
  const b = await connect('sat.test', 'e1n0', 'other-token', { stay: '1' });
  await wait(() => bodyOf(home, 'lobby', 'walker') && bodyOf(sat, 'e1n0', 'other'), 'both seated');
  Object.assign(home.ball, { room: 'lobby', x: 6, y: 0.34, z: 2, vx: 3, vy: 0, vz: 0 });
  await wait(() => b.messages.some((m) => m.type === 'ball'), 'the ball told on the other host');
  const ball = b.messages.filter((m) => m.type === 'ball').at(-1);
  assert.ok(ball.x < -6 && ball.x > -14, `in the block's metres the plaza's ball is to the west (x ${ball.x})`);
});

// 🧱 What is built in the satellite's block is home's: mirrored there, and taken out from there through home.
test('things built in the block on the other host are home\'s: seen there, and taken out from there through home', async (t) => {
  const { home, sat, connect, bodyOf } = await twoHosts(t);
  const shape = { name: 'Box', boxes: [{ x: 0, y: 0.5, z: 0, w: 1, h: 1, d: 1 }] };
  const id = await home.store.identity();
  await home.store.commit({ room: 'e1n0', owner: id.owner, objectId: 'crate', baseVersion: -1, x: 3, z: 3, prompt: 'a crate' }, shape);
  home.builders.broadcast('e1n0');
  await wait(() => sat.store.objects('e1n0').some((o) => o.id === 'crate'), 'the crate mirrored on the other host');
  const b = await connect('sat.test', 'e1n0', 'walker-token', { stay: '1' });
  await wait(() => bodyOf(sat, 'e1n0', 'walker'), 'seated there');
  await wait(() => b.messages.some((m) => Array.isArray(m.objects) && m.objects.some((o) => o.id === 'crate')), 'the page shown the crate');
  b.say({ type: 'remove', objectId: 'crate', in: 'e1n0' });
  await wait(() => !home.store.stored('e1n0').some((o) => o.id === 'crate'), 'taken out of home\'s store');
  await wait(() => !sat.store.objects('e1n0').some((o) => o.id === 'crate'), 'and of the mirror');
});

test('a page keeps only its home identity: building from the satellite is done as itself at home', async (t) => {
  const crashes = [];
  const { home, sat, connect } = await twoHosts(t, { deaths: {
    read: async () => 0, count: async () => 0,
    countDrone: (name, kind) => crashes.push([name, kind]),
  } });
  const a = await connect('home.test', 'lobby', 'walker-token', { stay: '1' });
  await wait(() => a.messages.some((m) => m.type === 'identity'), 'an identity at home');
  const { owner, token, droneName } = a.messages.find((m) => m.type === 'identity');
  // The page brings its home token to the satellite.
  const ws = new WebSocket(`ws://127.0.0.1:${sat.server.address().port}/play?` + new URLSearchParams({ room: 'e1n0', protocol: (await import('../world.mjs')).PROTOCOL, account: '1', stay: '1' }));
  const msgs = [];
  ws.on('message', (raw) => msgs.push(JSON.parse(raw)));
  await once(ws, 'open');
  t.after(() => ws.close());
  ws.send(JSON.stringify({ type: 'identity', token, surface: 'ff1' }));
  ws.send(JSON.stringify({ type: 'account', accessToken: 'walker-token' }));
  await wait(() => [...(sat.rooms.get('e1n0')?.sessions.values() || [])].some((m) => m.homeToken === token), 'the satellite keeps the home token');
  await wait(() => msgs.some(m => m.type === 'identity'), 'home reserves the name for the satellite');
  const identity = msgs.find(m => m.type === 'identity');
  assert.deepEqual([identity.droneName, identity.owner, identity.token], [droneName, owner, token]);
  assert.equal(identity.homeIdentity, true);
  await wait(() => msgs.some(m => m.type === 'presence' && m.self?.name === droneName), 'same public drone name on both hosts');
  await wait(() => msgs.some(m => m.type === 'presence' && m.self?.surface === 'ff1' && m.self.handle === 'walker'), 'FF1 with a verified handle');
  const list = await (await fetch(`http://127.0.0.1:${sat.server.address().port}/people`)).json();
  assert.deepEqual(list.ff1Sessions, [{ drone: droneName, handle: 'walker', room: 'e1n0', where: null, country: null, sameNetworkAs: [] }]);
  ws.send(JSON.stringify({ type: 'take-drone' }));
  await wait(() => msgs.some(m => m.type === 'presence' && m.self?.drone), 'FF1 is in drone mode');
  ws.send(JSON.stringify({ type: 'crash', x: 0, y: 0, z: 0, drone: 'another-drone-1' }));
  await wait(() => crashes.length, 'the home ledger counted the satellite crash');
  assert.deepEqual(crashes, [[droneName, 'crash']]);
  // What home makes of it is the same owner the page has at home.
  assert.equal((await home.store.identity(token)).owner, owner);
});

test('a build asked in the block on the other host is made at home, for the page\'s own identity, and shown there', async (t) => {
  const { home, sat, connect, bodyOf, ports } = await twoHosts(t, { builderToken: 'builder-secret-for-the-two-host-test-0123456789' });
  const worker = connectBuilder({ url: `ws://127.0.0.1:${ports['home.test']}/builder`, token: 'builder-secret-for-the-two-host-test-0123456789',
    generate: async () => ({ name: 'Box', boxes: [{ x: 0, y: 0.5, z: 0, w: 1, h: 1, d: 1 }] }) });
  t.after(() => worker.close?.());
  await wait(() => home.builders.workers.size === 1, 'a builder at home');
  const a = await connect('home.test', 'lobby', 'walker-token', { stay: '1' });
  await wait(() => a.messages.some((m) => m.type === 'identity'), 'an identity at home');
  const { owner, token } = a.messages.find((m) => m.type === 'identity');
  const ws = new WebSocket(`ws://127.0.0.1:${ports['sat.test']}/play?` + new URLSearchParams({ room: 'e1n0', protocol: PROTOCOL, account: '1', stay: '1' }));
  const msgs = [];
  ws.on('message', (raw) => msgs.push(JSON.parse(raw)));
  await once(ws, 'open');
  t.after(() => ws.close());
  ws.send(JSON.stringify({ type: 'identity', token }));
  ws.send(JSON.stringify({ type: 'account', accessToken: 'walker-token' }));
  await wait(() => bodyOf(sat, 'e1n0', 'walker'), 'seated on the other host');
  ws.send(JSON.stringify({ type: 'prompt', prompt: 'a box', rid: 'ask-1', in: 'e1n0' }));
  await wait(() => home.store.stored('e1n0').length === 1, 'the box in home\'s store', 8000);
  assert.equal(home.store.stored('e1n0')[0].owner, owner, 'made as the page\'s own identity at home');
  await wait(() => msgs.some((m) => m.type === 'build-result' && m.rid === 'ask-1' && !m.error), 'the page told it is made');
  await wait(() => sat.store.objects('e1n0').length === 1, 'and the box shown on the other host');
});
