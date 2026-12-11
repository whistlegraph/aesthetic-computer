// 🔔 Laklok (laklok.mjs): a partition of the lattice (partitions.mjs), the top
// of a clock tower where bodies arrive, and its chat joined to AC's
// laer-klokken room (partition-chat.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, placeFor, worldPlace, halfOf, roofBoxes, WORLD, HOME_ROOM } from '../world.mjs';
import { cube, key, word, fromKey, fromWord, same, isCube, ORIGIN } from '../lattice.mjs';
import { PARTITIONS, partition, partitionKey, clearOfOrigin, crossing, CROSS } from '../partitions.mjs';
import { AC_WINDOWS } from '../ac-window.mjs';
import { LAKLOK, LAKLOK_WORDS, LAKLOK_CUBE, LAKLOK_ADDRESS, LAKLOK_DIALS, BELFRY, laklokBoxes, paintLaklok, laklokSpawn } from '../laklok.mjs';
import { PARTITION_CHAT_MAX, stamp, stamped, isStamped, plain, heardLine, subOf, partitionChat } from '../partition-chat.mjs';

test('laklok is a partition: a cube of the lattice that is its own room, under its numbers and each of its words', () => {
  assert.equal(LAKLOK, 'c0x4y0z0');
  assert.equal(LAKLOK_ADDRESS, '4,0,0');
  assert.ok(same(fromKey(LAKLOK), LAKLOK_CUBE));
  for (const one of [true, false]) {
    assert.equal(placeFor(LAKLOK, one), LAKLOK);
    assert.equal(placeFor(key(fromWord('4,0,0')), one), LAKLOK, 'as the page asks for it by its numbers');
    for (const w of LAKLOK_WORDS) assert.equal(placeFor(w, one), LAKLOK, w);
  }
  assert.deepEqual([...LAKLOK_WORDS], ['laklok', 'laer-klokken', 'klokken']);
  assert.equal(placeFor('studio', true), 'studio', 'a room made by name is still itself');
  assert.equal(placeFor('basement', true), HOME_ROOM, 'a place in the old world is still the one room');
  for (const other of ['c0x1y0z0', 'c0x4y0z1', 'c0x5y0z0', 'c0x4y1z0', 'c1x4y0z0']) {
    assert.equal(placeFor(other, true), HOME_ROOM, `${other}: a cube that is no partition is still home`);
    assert.equal(worldPlace(other), true);
  }
  assert.equal(worldPlace(LAKLOK), false, 'its own room, on its own block');
  assert.equal(halfOf(LAKLOK), WORLD);
  assert.match(LAKLOK, /^[a-z0-9-]{1,32}$/, 'a key the server takes as a room');
});

test('every partition has one cube and its own words, outside the origin\'s neighbourhood', () => {
  assert.equal(new Set(PARTITIONS.map((p) => p.key)).size, PARTITIONS.length, 'one cube to a partition');
  const words = PARTITIONS.flatMap((p) => p.words);
  assert.equal(new Set(words).size, words.length, 'no word names two');
  for (const p of PARTITIONS) {
    assert.ok(isCube(p.cube) && p.cube.level === 0, p.name);
    assert.ok(clearOfOrigin(p.cube), `${p.name} at ${p.address} is not among the cubes round the origin`);
    assert.equal(partition(p.key), p);
    for (const w of p.words) { assert.match(w, /^[a-z0-9-]{1,32}$/); assert.equal(fromKey(w), null); assert.equal(partition(w), p); }
    assert.equal(p.address, word(p.cube));
    if (p.chat) assert.match(p.chat.host, /^chat(-[a-z]+)?\.aesthetic\.computer$/, 'a partition\'s chat is one of AC\'s own');
  }
  for (const near of [cube(1, 0, 0), cube(3, 0, 3), cube(0, 0, 2), ORIGIN]) assert.equal(clearOfOrigin(near), false);
  for (const far of [cube(4, 0, 0), cube(-1, 0, 0), cube(0, 0, 4)]) assert.equal(clearOfOrigin(far), true);
  assert.equal(partition('studio'), null); assert.equal(partitionKey(undefined), null);
  assert.deepEqual(partition('laklok').chat, { room: 'laer-klokken', host: 'chat-clock.aesthetic.computer' });
});

test('the belfry is the structure and nothing else: pillars, rails and the housing are solid, and bodies arrive clear of them', () => {
  const boxes = laklokBoxes(), half = halfOf(LAKLOK), roof = roofBoxes(half, LAKLOK);
  assert.ok(roof[0].slab, 'the deck is the room\'s block');
  assert.deepEqual(roof.slice(1), [...boxes]);
  assert.equal(roofBoxes(halfOf('studio'), 'studio').some((b) => b.belfry), false, 'another room has none of it');
  for (const b of boxes) assert.equal(b.type, 'box', 'pmove takes it for a solid');
  assert.equal(boxes.filter((b) => b.belfry === 'pillar').length, 4);
  assert.equal(boxes.filter((b) => b.belfry === 'rail').length, 4);
  const housing = boxes.find((b) => b.belfry === 'housing');
  assert.ok(housing.yMin >= 6, 'room to stand and jump under the housing');
  const low = boxes.filter((b) => b.yMin < 3);
  const seen = new Set();
  for (let seat = 0; seat < 16; seat++) {
    const s = laklokSpawn(seat);
    assert.ok(Math.abs(s.x) < half - 1 && Math.abs(s.z) < half - 1, `seat ${seat} is on the top`);
    assert.equal(low.some((b) => s.x > b.xMin - 0.5 && s.x < b.xMax + 0.5 && s.z > b.zMin - 0.5 && s.z < b.zMax + 0.5), false, `seat ${seat} is clear of the stone`);
    assert.ok(Math.hypot(s.x, s.z) > BELFRY.bell.wide, `seat ${seat} is not under the bell`);
    seen.add(`${s.x},${s.z}`);
  }
  assert.equal(seen.size, 16, 'no two bodies arrive in one place');
  assert.equal(LAKLOK_DIALS.length, 4, 'a dial to each side');
  let drawn = 0, top = 0;
  paintLaklok({ box: (cx, cy, cz, w, h, d) => { drawn++; top = Math.max(top, cy + h / 2); assert.ok([cx, cy, cz, w, h, d].every(Number.isFinite) && w > 0 && h > 0 && d > 0); } });
  assert.ok(drawn > 100 && top > 20, 'a tower\'s top: a housing with its dials and a spire over it');
  assert.equal(AC_WINDOWS.some((w) => w.rooms.includes(LAKLOK)), false, 'no screen stands on it');
});

test('a line said in a partition carries where its body stood, within AC\'s cap', () => {
  assert.equal(stamp({ x: 63.46, y: 1.7, z: -2.2 }), 'rax 63.5,1.7,-2.2');
  assert.equal(stamp({ x: 64, y: 0, z: -0.04 }), 'rax 64,0,0');
  assert.equal(stamped('hej  alle', { x: 63.5, y: 1.7, z: -2.2 }), 'hej alle rax 63.5,1.7,-2.2');
  const long = stamped('a'.repeat(140), { x: -1234.5, y: 99.9, z: 1234.5 });
  assert.equal(long.length, PARTITION_CHAT_MAX);
  assert.ok(long.endsWith(' rax -1234.5,99.9,1234.5'), 'the words give way, not the stamp');
  assert.equal(stamped('   ', { x: 0, y: 0, z: 0 }), '');
  for (const yes of ['hej rax 63.5,1.7,-2.2', 'rax 0,0,0', long]) assert.equal(isStamped(yes), true, yes);
  for (const no of ['hej', 'rax 63.5,1.7', 'rax 1,2,3 hej', 'thorax 1,2,3', 'rax 1,2,3.45']) assert.equal(isStamped(no), false, no);
});

test('what is said in AC\'s room becomes a line of rax\'s buffer; a deleted one and one from a partition do not', () => {
  assert.equal(plain('går vi på øl? Ærø — “ja”…'), 'gaar vi paa oel? Aeroe - "ja"...');
  assert.equal(plain('hej 🔔🔔 你好 du'), 'hej * * du');
  assert.deepEqual(heardLine({ from: '@snakes', text: 'vi ses måske', when: 'x' }), { handle: 'snakes', name: null, text: 'vi ses maaske' });
  assert.deepEqual(heardLine({ from: 'a viewer', via: 'youtube', text: 'hi' }), { handle: null, name: 'aviewer', text: 'hi' }, 'a relayed guest is a name, not a handle');
  assert.equal(heardLine({ from: '@gone', text: '[deleted]', deleted: true }), null);
  assert.equal(heardLine({ from: '@alki', text: 'hej rax 63.5,1.7,-2.2' }), null, 'heard from rax already');
  assert.equal(heardLine({ from: '@e', text: '   ' }), null);
  assert.equal(heardLine(null), null);
});

test('an eye that flies into a partition\'s cube is in it, and one that flies out is home, at the same place in the lattice', () => {
  const H = HOME_ROOM;
  assert.equal(crossing(H, H, { x: 0, y: 5, z: 0 }), null, 'over the origin');
  assert.equal(crossing(H, H, { x: 55, y: 5, z: 0 }), null, 'a metre short of the cube');
  assert.equal(crossing(H, H, { x: 64, y: 5, z: 9 }), null, 'beside it');
  assert.equal(crossing(H, H, { x: 64, y: -9, z: 0 }), null, 'under it, by the shaft');
  assert.deepEqual(crossing(H, H, { x: 57, y: 5, z: -3 }), { to: LAKLOK, at: { x: -7, y: 5, z: -3 } });
  assert.deepEqual(crossing(H, H, { x: 64, y: 30, z: 0 }), { to: LAKLOK, at: { x: 0, y: 30, z: 0 } }, 'by the spire too');
  assert.equal(crossing(LAKLOK, H, { x: -7, y: 5, z: -3 }), null, 'in it');
  assert.equal(crossing(LAKLOK, H, { x: -9.5, y: 5, z: 0 }), null, 'a little out is still in: the line does not chatter');
  assert.deepEqual(crossing(LAKLOK, H, { x: -10.5, y: 5, z: 2 }), { to: H, at: { x: 53.5, y: 5, z: 2 } });
  assert.equal(crossing(H, H, { x: 53.5, y: 5, z: 2 }), null, 'and home there is not in again');
  assert.ok(CROSS.OUT > CROSS.IN);
  assert.equal(crossing('studio', H, { x: 500, y: 0, z: 0 }), null, 'a room made by name has no way through the air');
  assert.equal(crossing(H, H, { x: NaN, y: 0, z: 0 }), null);
});

// A stand-in for the chat server's socket: what was sent, and a way to say things to the page.
function fakeSocket() {
  const made = [];
  class Socket {
    constructor(url) { this.url = url; this.sent = []; this.closed = false; made.push(this); }
    send(data) { this.sent.push(JSON.parse(data)); }
    close() { this.closed = true; }
    hear(type, content) { this.onmessage?.({ data: JSON.stringify({ type, content: typeof content === 'object' ? JSON.stringify(content) : content }) }); }
  }
  return { Socket, made };
}
const jwt = (sub) => `x.${Buffer.from(JSON.stringify({ sub })).toString('base64url')}.y`;

test('partition-chat: the room is heard only while in the partition, and a line is said there as the page\'s own account', async () => {
  const { Socket, made } = fakeSocket(), heard = [];
  let token = jwt('auth0|ada'), clock = 0;
  const join = partitionChat({ Socket, heard: (l) => heard.push(l), token: async () => token, now: () => clock, fetch: async () => { throw new Error('not asked'); } });
  join.tick(null);
  assert.equal(made.length, 0, 'no partition, no socket');
  assert.equal(await join.say('hej', { x: 1, y: 2, z: 3 }), 'no-join');
  const chat = partition('laklok').chat;
  join.tick(chat); join.tick(chat);
  assert.equal(made.length, 1, 'one socket');
  assert.equal(made[0].url, 'wss://chat-clock.aesthetic.computer');
  assert.deepEqual(made[0].sent, [], 'coming in says nothing: no token is sent to listen');
  made[0].onopen();
  made[0].hear('connected', { messages: [{ from: '@a', text: 'one' }, { from: '@b', text: 'two rax 1,2,3' }, { from: '@c', text: 'three' }, { from: '@d', text: 'four' }, { from: '@e', text: 'fem på' }] });
  assert.deepEqual(heard.map((l) => l.text), ['three', 'four', 'fem paa'], 'the last few on coming in, none of them from a partition');
  made[0].hear('message', { from: '@snakes', text: 'hej tårn' });
  made[0].hear('message', { from: '@ada', text: 'hej rax 63.5,1.7,-2.2' });
  made[0].hear('message:hearts', { for: 'x' });
  assert.deepEqual(heard.slice(3), [{ handle: 'snakes', name: null, text: 'hej taarn' }], 'heard as said; the page\'s own line is not heard twice');
  // Out: with the token and its account, and where the body stood.
  assert.equal(await join.say('hej fra taarnet', { x: 63.46, y: 1.7, z: -2.2 }), 'sent');
  assert.deepEqual(made[0].sent, [{ type: 'chat:message', content: { text: 'hej fra taarnet rax 63.5,1.7,-2.2', token, sub: 'auth0|ada' } }]);
  assert.equal(await join.say('  ', { x: 0, y: 0, z: 0 }), 'empty');
  // No sign-in: heard here, not said there, and told so once.
  token = null;
  assert.equal(await join.say('psst', { x: 0, y: 0, z: 0 }), 'no-sign-in');
  assert.equal(await join.say('psst', { x: 0, y: 0, z: 0 }), 'no-sign-in');
  assert.equal(made[0].sent.length, 1);
  assert.equal(heard.filter((l) => l.name === 'partition-chat').length, 1);
  // The chat server's refusal is said.
  made[0].hear('unauthorized', { message: 'Please login and/or subscribe.' });
  assert.match(heard.at(-1).text, /not sent on/);
  // Leaving the partition closes it; coming back opens another.
  join.tick(null);
  assert.equal(made[0].closed, true);
  made[0].hear?.('message', { from: '@late', text: 'too late' });
  assert.equal(heard.some((l) => l.text === 'too late'), false, 'nothing is heard after leaving');
  join.tick(chat);
  assert.equal(made.length, 2);
  // A dropped socket is tried again, not at once.
  made[1].onclose();
  join.tick(chat);
  assert.equal(made.length, 2);
  clock += 6000; join.tick(chat);
  assert.equal(made.length, 3);
});

test('the account a token is for: off the token, else asked of the sign-in service', async () => {
  assert.equal(await subOf(jwt('auth0|ada'), async () => { throw new Error('not asked'); }), 'auth0|ada');
  const asked = [];
  assert.equal(await subOf('opaque', async (url, o) => { asked.push([url, o.headers.Authorization]); return { ok: true, json: async () => ({ sub: 'auth0|bo' }) }; }), 'auth0|bo');
  assert.deepEqual(asked, [['https://aesthetic.us.auth0.com/userinfo', 'Bearer opaque']]);
  assert.equal(await subOf('opaque', async () => ({ ok: false })), null);
  assert.equal(await subOf('opaque', async () => { throw new Error('down'); }), null);
});

async function serve() {
  const dir = await mkdtemp(join(tmpdir(), 'rax-laklok-'));
  const app = createRaxServer({ oneRoom: true, stateDir: dir, listHandles: async () => ['ada', 'bo', 'cy'], verifyIdentity: async (token) => ({ handle: token, sub: `acct-${token}` }) });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  return { app, port: app.server.address().port };
}
const join_ = async (port, room, handle) => {
  const ws = new WebSocket(`ws://127.0.0.1:${port}/play?room=${room}&protocol=${PROTOCOL}&account=1`);
  ws.got = []; ws.shots = [];
  ws.on('message', (raw) => { let d; try { d = JSON.parse(raw); } catch { return; } (d.type === 'snapshot' ? ws.shots : ws.got).push(d); });
  await once(ws, 'open');
  ws.send(JSON.stringify({ type: 'identity' }));
  ws.send(JSON.stringify({ type: 'account', accessToken: handle }));
  return ws;
};
const until = async (what, ms = 4000) => { for (let i = 0; i < ms / 10; i++) { if (await what()) return true; await delay(10); } return false; };

test('the server keeps laklok as its own room under its words and its cube, stands bodies on the tower\'s top, and takes no part in the chat\'s join', async () => {
  const { app, port } = await serve();
  try {
    for (const file of ['partitions.mjs', 'partition-chat.mjs', 'laklok.mjs']) {
      const res = await fetch(`http://127.0.0.1:${port}/${file}`);
      assert.equal(res.status, 200, file);
      assert.match(res.headers.get('content-type'), /javascript/);
    }
    for (const gone of ['pieces/laklok-board.mjs', 'pieces/laklok-clock.mjs']) assert.equal((await fetch(`http://127.0.0.1:${port}/${gone}`)).status, 404, gone);
    const a = await join_(port, 'laer-klokken', 'ada'), b = await join_(port, LAKLOK, 'bo'), c = await join_(port, HOME_ROOM, 'cy');
    const seated = (ws) => ws.got.find((d) => d.type === 'presence' && d.self?.seat >= 0)?.self.seat;
    assert.ok(await until(() => [a, b, c].every((ws) => seated(ws) >= 0)), 'all three are seated');
    assert.ok(await until(() => a.got.some((d) => d.type === 'presence' && d.members.length === 2)), 'a word and the cube are one room, and home is another');
    assert.equal(c.got.filter((d) => d.type === 'presence').at(-1).members.length, 1);
    assert.ok(await until(() => c.got.some(d => d.type === 'beyond' && d.people.some(p => p[1] === '@ada'))),
      'a player on the tower is visible at Origin in one-room mode');
    await delay(600);
    const body = a.shots.at(-1).players.find(Boolean);
    assert.ok(body.onGround && Math.abs(body.y - 1.7) < 0.05 && body.yaw === 0, `stood on the top: ${JSON.stringify({ y: body.y, onGround: body.onGround })}`);
    a.send(JSON.stringify({ type: 'say', text: 'hej fra rax' }));
    assert.ok(await until(() => b.got.some((d) => d.type === 'said' && d.text === 'hej fra rax')), 'heard in the partition');
    assert.ok(await until(() => a.got.some((d) => d.type === 'said' && d.text === 'hej fra rax' && d.seat === seated(a))), 'and come back to the one who said it, which is when its page says it on');
    await delay(150);
    assert.equal(c.got.some((d) => d.type === 'said'), false, 'and not outside it');
    for (const ws of [a, b, c]) ws.close();
  } finally { await app.close(); }
});
