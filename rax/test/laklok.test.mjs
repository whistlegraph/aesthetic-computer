// 🔔 Laklok (laklok.mjs): a partition of the lattice, the top of a clock tower,
// with the real `laklok` page in a window and a read-only board of the chat's last lines.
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
import { PARTITIONS, partition, partitionKey, clearOfOrigin } from '../partitions.mjs';
import * as clock from '../pieces/laklok-clock.mjs';
import { AC_WINDOWS } from '../ac-window.mjs';
import { textWidth, createPanel } from '../panel.mjs';
import * as board from '../pieces/laklok-board.mjs';
import { LAKLOK, LAKLOK_WORDS, LAKLOK_CUBE, LAKLOK_ADDRESS, LAKLOK_WINDOW, LAKLOK_BOARD, LAKLOK_CLOCKS, BELFRY, LAKLOK_INK, laklokBoxes, paintLaklok, laklokTime, laklokSpawn, laklokAddress, laklokWritesHere, plain, laklokLines, laklokRows, laklokFeed, ago } from '../laklok.mjs';

test('laklok is a partition: a cube of the lattice that is its own room, under its numbers and each of its words', () => {
  assert.equal(LAKLOK, 'c0x4y0z0');
  assert.equal(LAKLOK_ADDRESS, '4,0,0');
  assert.ok(same(fromKey(LAKLOK), LAKLOK_CUBE));
  for (const one of [true, false]) {
    assert.equal(placeFor(LAKLOK, one), LAKLOK);
    assert.equal(placeFor(key(fromWord('4,0,0')), one), LAKLOK, 'as the page asks for it by its numbers');
    for (const word of LAKLOK_WORDS) assert.equal(placeFor(word, one), LAKLOK, word);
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
    assert.ok(!same(p.cube, ORIGIN));
    assert.equal(partition(p.key), p); assert.equal(partitionKey(p.address), null, 'numbers are made a key by the page, not here');
    for (const w of p.words) { assert.match(w, /^[a-z0-9-]{1,32}$/); assert.equal(fromKey(w), null); assert.equal(partition(w), p); }
    assert.equal(p.address, word(p.cube));
  }
  for (const near of [cube(1, 0, 0), cube(3, 0, 3), cube(0, 0, 2), ORIGIN]) assert.equal(clearOfOrigin(near), false);
  for (const far of [cube(4, 0, 0), cube(-1, 0, 0), cube(0, 0, 4)]) assert.equal(clearOfOrigin(far), true);
  assert.equal(partition('studio'), null); assert.equal(partitionKey(undefined), null);
});

test('the belfry: pillars, rails and the housing are solid, clear of the screens and of where bodies arrive', () => {
  const boxes = laklokBoxes(), roof = roofBoxes(halfOf(LAKLOK), LAKLOK);
  assert.ok(roof[0].slab, 'the deck is the room\'s block');
  assert.deepEqual(roof.slice(1), [...boxes]);
  assert.equal(roofBoxes(halfOf('studio'), 'studio').some((b) => b.belfry), false, 'another room has none of it');
  for (const b of boxes) assert.equal(b.type, 'box', 'pmove takes it for a solid');
  assert.equal(boxes.filter((b) => b.belfry === 'pillar').length, 4);
  assert.equal(boxes.filter((b) => b.belfry === 'rail').length, 4);
  const housing = boxes.find((b) => b.belfry === 'housing');
  assert.ok(housing.yMin >= 6, 'room to stand and jump under the housing');
  const low = boxes.filter((b) => b.yMin < 3);
  const inBox = (x, z, r = 0.5) => low.some((b) => x > b.xMin - r && x < b.xMax + r && z > b.zMin - r && z < b.zMax + r);
  for (let seat = 0; seat < 16; seat++) { const s = laklokSpawn(seat); assert.equal(inBox(s.x, s.z), false, `seat ${seat} is clear`); }
  for (const p of [LAKLOK_WINDOW, LAKLOK_BOARD]) {
    assert.equal(inBox(p.x - p.w / 2, p.z, 0) || inBox(p.x + p.w / 2, p.z, 0), false, `${p.id} is clear of the stone`);
    assert.ok(p.y + p.h / 2 < housing.yMin, `${p.id} is under the housing`);
  }
  assert.equal(LAKLOK_CLOCKS.length, 5);
  assert.deepEqual(LAKLOK_CLOCKS.slice(0, 4).map((c) => c.yaw).sort((a, b) => a - b), [0, 90, 180, 270], 'a face to each side');
  for (const c of LAKLOK_CLOCKS.slice(0, 4)) assert.ok(c.y - c.h / 2 > housing.yMin && c.y + c.h / 2 < housing.yMax && Math.max(Math.abs(c.x), Math.abs(c.z)) > BELFRY.housing.half, `${c.id} is on the housing, outside it`);
  assert.equal(new Set([...LAKLOK_CLOCKS, LAKLOK_BOARD, LAKLOK_WINDOW].map((c) => c.id)).size, 7);
  // It is drawn from the same list, in solid triangles.
  let drawn = 0, top = 0;
  paintLaklok({ box: (cx, cy, cz, w, h, d) => { drawn++; top = Math.max(top, cy + h / 2); assert.ok([cx, cy, cz, w, h, d].every(Number.isFinite) && w > 0 && h > 0 && d > 0); } });
  assert.ok(drawn > 40 && top > 20, 'a tower\'s top: a housing and a spire over it');
});

test('the clocks tell Copenhagen\'s time', () => {
  const winter = laklokTime(Date.parse('2026-12-05T12:30:00Z')), summer = laklokTime(Date.parse('2026-07-01T22:15:30Z'));
  assert.deepEqual([winter.h, winter.m, winter.s], [13, 30, 0], 'an hour ahead of UTC in winter');
  assert.deepEqual([summer.h, summer.m, summer.s], [0, 15, 30], 'two in summer, and past midnight is the next day\'s first hour');
  assert.equal(winter.hour, 1.5 / 12); assert.equal(winter.minute, 0.5); assert.equal(summer.second, 0.5);
  assert.equal(clock.act, undefined);
  const face = (ms) => { const p = createPanel({ ...LAKLOK_CLOCKS[0], piece: { paint: clock.paint }, host: { clock: { now: () => ms } } }); p.step(); return p; };
  const noon = face(Date.parse('2026-12-05T11:00:00Z')), three = face(Date.parse('2026-12-05T14:00:00Z'));
  const dark = (p, fx, fy) => p.pixels[(Math.round(fy * (p.rows - 1)) * p.cols + Math.round(fx * (p.cols - 1))) * 4] < 100;
  assert.ok(dark(noon, 0.5, 0.3) && !dark(noon, 0.7, 0.5), 'at twelve both hands point up');
  assert.ok(dark(three, 0.7, 0.5), 'at three the hour hand points east');
  assert.ok(!dark(noon, 0.3, 0.6), 'the dial is light');
});

test('its screens stand on the platform, clear of each other, and bodies arrive in front of them facing north', () => {
  const half = halfOf(LAKLOK);
  const span = (p) => [p.x - p.w / 2, p.x + p.w / 2];
  for (const p of [LAKLOK_WINDOW, LAKLOK_BOARD]) {
    const [left, right] = span(p);
    assert.ok(left > -half && right < half && Math.abs(p.z) < half, `${p.id} is on the platform`);
    assert.ok(p.y - p.h / 2 > 0, `${p.id} is off the floor`);
    assert.ok(Math.abs(p.cols / p.rows - p.w / p.h) < 0.01, `${p.id} has square pixels`);
  }
  assert.ok(span(LAKLOK_BOARD)[1] < span(LAKLOK_WINDOW)[0], 'the board is beside the window, not over it');
  const seen = new Set();
  for (let seat = 0; seat < 16; seat++) {
    const s = laklokSpawn(seat);
    assert.ok(Math.abs(s.x) < half - 1 && s.z < LAKLOK_WINDOW.z - 2 && s.z > -half + 1, `seat ${seat} is on the platform, south of the screens`);
    assert.equal(s.yaw, 0);
    seen.add(`${s.x},${s.z}`);
  }
  assert.equal(seen.size, 16, 'no two bodies arrive in one place');
});

test('the window is the real laklok page, only in the laklok room', () => {
  const win = AC_WINDOWS.find((w) => w.id === LAKLOK_WINDOW.id);
  assert.ok(win, 'registered with the AC windows');
  assert.equal(win.piece, 'laklok', 'the piece is asked for by its name, not by the room\'s key');
  assert.deepEqual(win.rooms, [LAKLOK]);
  assert.equal(new Set(AC_WINDOWS.map((w) => w.id)).size, AC_WINDOWS.length, 'one id to a window');
});

test('the board reads AC\'s public endpoint: beside the page on AC, by name elsewhere', () => {
  assert.equal(laklokAddress({ hostname: 'aesthetic.computer' }), '/api/chat-messages?instance=clock&limit=24');
  assert.equal(laklokAddress({ hostname: 'rax.ac' }), 'https://aesthetic.computer/api/chat-messages?instance=clock&limit=24');
  assert.equal(laklokAddress({ hostname: 'localhost' }), 'https://aesthetic.computer/api/chat-messages?instance=clock&limit=24');
  assert.equal(laklokAddress({ hostname: 'notaesthetic.computer' }).startsWith('https://aesthetic.computer/'), true);
  assert.equal(laklokWritesHere({ hostname: 'aesthetic.computer' }), true);
  assert.equal(laklokWritesHere({ hostname: 'rax.ac' }), false);
});

test('a line is put in the board\'s letters', () => {
  assert.equal(plain('går vi på øl? Ærø — “ja”…'), 'gaar vi paa oel? Aeroe - "ja"...');
  assert.equal(plain('café  naïve\n ok'), 'cafe naive ok');
  assert.equal(plain('hej 🔔🔔 你好 du'), 'hej * * du');
  assert.match(plain('@snakes måske imorgen'), /^[\x20-\x7e]*$/);
});

test('the endpoint\'s answer becomes lines: deleted ones are left out, and nothing but who, what and when is kept', () => {
  const lines = laklokLines({ messages: [
    { id: 'a', from: '@alki', text: 'snarest!', when: '2026-12-05T18:38:59.233Z', permalink: 'https://mime.ac/laer-klokken~Psj', hearts: 2 },
    { id: 'b', from: '@gone', text: '[deleted]', deleted: true, when: '2026-12-05T19:00:00Z' },
    { id: 'c', from: '@snakes', text: 'vi ses måske', when: '2026-12-05T21:53:09.132Z' },
    { id: 'd', from: '@e', text: '🔔', when: 'x' },
    { id: 'e', text: 'no name', when: '2026-12-05T22:00:00Z' },
    null, { from: '@x' },
  ] });
  assert.deepEqual(lines.map((l) => [l.from, l.text]), [['@alki', 'snarest!'], ['@snakes', 'vi ses maaske'], ['@e', '*'], ['anon', 'no name']]);
  assert.deepEqual(Object.keys(lines[0]).sort(), ['at', 'from', 'text']);
  assert.equal(lines[2].at, 0);
  assert.equal(laklokLines({ message: 'Internal' }), null);
  assert.equal(laklokLines(null), null);
  assert.equal(laklokLines({ messages: Array.from({ length: 40 }, (_, k) => ({ from: '@a', text: `n${k}`, when: 0 })) }).at(-1).text, 'n39');
  assert.equal(laklokLines({ messages: Array.from({ length: 40 }, (_, k) => ({ from: '@a', text: `n${k}`, when: 0 })) }).length, 24);
});

test('lines are broken to the board\'s width, and no row runs off it', () => {
  const width = LAKLOK_BOARD.cols - 10, measure = (t) => textWidth(t);
  const lines = [{ from: '@jeffrey', text: 'a line long enough that it has to go on under itself more than once, set in from the name above it' },
    { from: '@x', text: 'h' + 'a'.repeat(120) }, { from: '@y', text: 'ok' }];
  const rows = laklokRows(lines, { width, measure });
  for (const row of rows) assert.ok(row.x + measure(row.text) <= width, `"${row.text}" fits`);
  assert.equal(rows.filter((r) => r.name).length, 3, 'one named row to a line');
  assert.equal(rows.at(-1).text, '@y ok');
  assert.equal(rows.filter((r) => !r.name).every((r) => r.x > 0), true, 'what goes under is set in');
  const said = (from) => rows.slice(rows.findIndex((r) => r.text.startsWith(from))).map((r) => r.text).join('');
  assert.ok(said('@x').replace(/ /g, '').includes('h' + 'a'.repeat(120)), 'a long word is cut, not lost');
});

test('how long ago', () => {
  const now = Date.parse('2026-12-05T12:00:00Z');
  assert.equal(ago(now - 20_000, now), 'now');
  assert.equal(ago(now - 5 * 60_000, now), '5m');
  assert.equal(ago(now - 3 * 3600_000, now), '3h');
  assert.equal(ago(now - 4 * 86400_000, now), '4d');
  assert.equal(ago(0, now), '');
});

test('the reader asks only while someone is in the room, without credentials, and keeps what it heard when a question fails', async () => {
  const asked = [];
  let answer = { ok: true, json: async () => ({ messages: [{ from: '@alki', text: 'hej', when: '2026-12-05T18:38:59Z' }] }) };
  const feed = laklokFeed({ where: { hostname: 'rax.ac' }, poll: 1000, fetch: async (url, options) => { asked.push({ url, options }); if (!answer) throw new Error('down'); return answer; } });
  assert.equal(feed.tick(0, false), null);
  assert.equal(asked.length, 0, 'nobody in the room: nothing is asked');
  assert.equal(feed.status(), 'waiting');
  await feed.tick(10, true);
  assert.equal(asked.length, 1);
  assert.equal(asked[0].url, 'https://aesthetic.computer/api/chat-messages?instance=clock&limit=24');
  assert.equal(asked[0].options.credentials, 'omit', 'no cookie or token goes with the question');
  assert.equal(asked[0].options.method, undefined, 'it only reads');
  assert.equal(asked[0].options.headers, undefined);
  assert.equal(asked[0].options.body, undefined);
  assert.equal(feed.status(), 'heard');
  assert.deepEqual(feed.lines().map((l) => l.text), ['hej']);
  assert.equal(feed.tick(500, true), null, 'not again before its time');
  answer = null;
  await feed.tick(1200, true);
  assert.equal(asked.length, 2);
  assert.deepEqual(feed.lines().map((l) => l.text), ['hej'], 'what was heard stays up');
  assert.equal(feed.status(), 'heard');
  feed.tick(1300, false);
  await feed.tick(1400, true);
  assert.equal(asked.length, 3, 'coming back in asks at once');
  assert.equal(feed.writesHere(), false);
  const never = laklokFeed({ where: { hostname: 'rax.ac' }, fetch: async () => ({ ok: false }) });
  await never.tick(0, true);
  assert.equal(never.status(), 'unreached');
  const quiet = laklokFeed({ where: { hostname: 'aesthetic.computer' }, fetch: async () => ({ ok: true, json: async () => ({ messages: [] }) }) });
  await quiet.tick(0, true);
  assert.equal(quiet.status(), 'quiet');
  assert.equal(quiet.writesHere(), true);
});

test('the board draws the lines and hears nothing', () => {
  assert.equal(board.act, undefined, 'no pointer or key is heard: it cannot be written on');
  assert.equal(board.keys, undefined);
  const lines = [{ from: '@alki', text: 'snarest!', at: Date.now() }, { from: '@snakes', text: 'vi ses maaske imorgen', at: Date.now() }];
  const inked = (state, writes) => {
    const panel = createPanel({ ...LAKLOK_BOARD, piece: board, host: { laklok: { lines: () => state.lines, status: () => state.status, writesHere: () => writes } } });
    panel.step();
    const hex = (k) => '#' + [0, 1, 2].map((c) => panel.pixels[k * 4 + c].toString(16).padStart(2, '0')).join('');
    const count = {};
    for (let k = 0; k < panel.cols * panel.rows; k++) count[hex(k)] = (count[hex(k)] || 0) + 1;
    return count;
  };
  const full = inked({ lines, status: 'heard' }, true), empty = inked({ lines: [], status: 'reading' }, false);
  assert.ok(full[LAKLOK_INK.handle] > 20, 'names are drawn');
  assert.ok(full[LAKLOK_INK.text] > empty[LAKLOK_INK.text], 'and what was said');
  assert.equal(empty[LAKLOK_INK.handle], undefined);
  assert.ok(empty[LAKLOK_INK.note] > 20 && full[LAKLOK_INK.note] > 20, 'how to write is said either way');
  assert.ok(full[LAKLOK_INK.ground] > LAKLOK_BOARD.cols * LAKLOK_BOARD.rows / 2);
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

test('the server keeps laklok as its own room under its words and its cube, serves its modules, and its room chat stays in the room', async () => {
  const { app, port } = await serve();
  try {
    for (const file of ['partitions.mjs', 'laklok.mjs', 'pieces/laklok-board.mjs', 'pieces/laklok-clock.mjs']) {
      const res = await fetch(`http://127.0.0.1:${port}/${file}`);
      assert.equal(res.status, 200, file);
      assert.match(res.headers.get('content-type'), /javascript/);
    }
    const a = await join_(port, 'laer-klokken', 'ada'), b = await join_(port, LAKLOK, 'bo'), c = await join_(port, HOME_ROOM, 'cy');
    const seated = (ws) => ws.got.find((d) => d.type === 'presence' && d.self?.seat >= 0)?.self.seat;
    assert.ok(await until(() => [a, b, c].every((ws) => seated(ws) >= 0)), 'all three are seated');
    assert.ok(await until(() => a.got.some((d) => d.type === 'presence' && d.members.length === 2)), 'both words are one room, and home is another');
    assert.equal(c.got.filter((d) => d.type === 'presence').at(-1).members.length, 1);
    // Bodies arrive on the tower's top and stay there: the deck holds them.
    await delay(600);
    const body = a.shots.at(-1).players.find(Boolean);
    assert.ok(body.onGround && Math.abs(body.y - 1.7) < 0.05 && body.yaw === 0, `stood on the deck: ${JSON.stringify({ y: body.y, onGround: body.onGround })}`);
    assert.ok(a.shots.at(-1).players.filter(Boolean).every((p) => p.z < 0 && Math.abs(p.x) < 4));
    a.send(JSON.stringify({ type: 'say', text: 'hej fra rax' }));
    assert.ok(await until(() => b.got.some((d) => d.type === 'said' && d.text === 'hej fra rax')), 'heard in the room');
    await delay(150);
    assert.equal(c.got.some((d) => d.type === 'said'), false, 'and not outside it');
    for (const ws of [a, b, c]) ws.close();
  } finally { await app.close(); }
});
