// 🤝 The trampoline's longest runs, traded with the Roblox room as counts alone (cross-tricks.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { crossLine, readCross, createCross, CROSS_KEYS } from '../cross-tricks.mjs';
import { trickEndLines } from '../trick-hud.mjs';
import { TRICK_GAMES } from '../trick-calls.mjs';
import { createRaxServer } from '../server.mjs';

// Roblox's memory-store map, standing in: what is kept under each key, and every call made.
function roblox(items = {}) {
  const calls = [];
  const fetch = async (url, options = {}) => {
    const id = String(url).split('/items/')[1].split('?')[0];
    calls.push({ id, method: options.method || 'GET', key: options.headers?.['x-api-key'], url: String(url), body: options.body && JSON.parse(options.body) });
    if (options.method === 'PATCH') { items[id] = JSON.parse(options.body).value; return new Response('{}'); }
    return id in items ? Response.json({ value: items[id] }) : new Response('{}', { status: 404 });
  };
  return { fetch, calls, items };
}

test('a line carries each game\'s longest runs, and nothing else is read back from one', () => {
  assert.equal(crossLine({ bounce: [30, 41, 22, 9], flip: [5] }), 'bounce 41 30 22; flip 5', 'longest first, three a game');
  assert.equal(crossLine({ bounce: [1, 1000, 2.5, '7', 12], kills: [9] }), 'bounce 12', 'only whole counts a run can be');
  assert.equal(crossLine({}), '');
  assert.deepEqual(readCross('bounce 41 30 22; flip 5'), { bounce: [41, 30, 22], flip: [5] });
  assert.deepEqual(readCross('flip 4 9 3 8; bounce 07 -3 1e2 @ada 12; kills 9; flip 99'), { bounce: [12], flip: [9, 8, 4] },
    'a name, a bad number, another game and a second line for a game are left out');
  for (const bad of [null, 42, {}, '', 'x'.repeat(300), '<b>bounce</b>']) assert.deepEqual(readCross(bad), { bounce: [], flip: [] });
});

test('a turn reads the Roblox room\'s line and writes ours, as counts with no names', async () => {
  const there = roblox({ [CROSS_KEYS.roblox]: 'bounce 38 25 19; flip 6' });
  let clock = 1000, board = { bounce: [['@bo', 9], ['@Ada', 7]], flip: [] };
  const cross = createCross({ key: 'k', leaders: game => board[game], fetch: there.fetch, now: () => clock });
  assert.deepEqual(cross.theirs('bounce'), [], 'nothing before the first turn');
  assert.equal(await cross.turn(), true);
  assert.deepEqual([cross.theirs('bounce'), cross.theirs('flip'), cross.theirs('kills')], [[38, 25, 19], [6], []]);
  const wrote = there.calls.find(c => c.method === 'PATCH');
  assert.deepEqual([wrote.id, wrote.body, wrote.key], [CROSS_KEYS.web, { value: 'bounce 9 7', ttl: '3888000s' }, 'k']);
  assert.ok(wrote.url.endsWith('/universes/10798286987/memory-store/sorted-maps/rax/items/tricks-web?allowMissing=true'));
  assert.ok(!/@|Ada/.test(JSON.stringify(there.calls)), 'no handle leaves');
  await cross.turn();
  assert.equal(there.calls.filter(c => c.method === 'PATCH').length, 1, 'an unchanged line is not written again');
  board = { bounce: [['@bo', 11]], flip: [] };
  await cross.turn();
  assert.equal(there.items[CROSS_KEYS.web], 'bounce 11', 'a new longest run is');
  clock += 13 * 60 * 60 * 1000;
  await cross.turn();
  assert.equal(there.calls.filter(c => c.method === 'PATCH').length, 3, 'and after half a day, so the item never expires');
  delete there.items[CROSS_KEYS.roblox];
  await cross.turn();
  assert.deepEqual(cross.theirs('bounce'), [], 'a line that is gone is an empty board');
});

test('with no key nothing is asked, and a failure keeps the rows already read', async () => {
  const there = roblox({ [CROSS_KEYS.roblox]: 'bounce 38' });
  const none = createCross({ key: '', leaders: () => [['@bo', 9]], fetch: there.fetch });
  assert.equal(await none.turn(), false);
  assert.equal(there.calls.length, 0);
  let down = false;
  const cross = createCross({ key: 'k', fetch: (...a) => (down ? Promise.reject(new Error('down')) : there.fetch(...a)) });
  await cross.turn();
  down = true;
  await cross.turn();
  assert.deepEqual(cross.theirs('bounce'), [38]);
  assert.ok(!there.calls.some(c => c.method === 'PATCH'), 'an empty board here writes no line');
});

test('a finished run shows the Roblox room\'s longest as one last row, under its name', () => {
  const lines = trickEndLines({ game: 'bounce', count: 7, rank: 2, top: [['@bo', 9], ['@Ada', 7]], roblox: [38, 25, 'x', 19, 4] }, TRICK_GAMES, '@ada');
  assert.deepEqual(lines.rows, [{ text: '1 @bo 9', own: false }, { text: '2 @Ada 7', own: true }, { text: 'roblox 38 25 19', own: false }]);
  assert.equal(trickEndLines({ game: 'bounce', count: 7, top: [['@bo', 9]], roblox: [] }, TRICK_GAMES).rows.length, 1, 'none: no row');
});

test('/tricks gives both boards to any reader, and takes nothing', async t => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-cross-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  await writeFile(join(dir, 'scores.json'), JSON.stringify({ v: 1, backfilled: 1, aged: 1, people: {
    bo: { name: '@bo', k: 0, d: 0, at: 1, tricks: { bounce: 9, flip: 3 } }, ada: { name: '@Ada', k: 0, d: 0, at: 1, tricks: { bounce: 7 } } } }));
  const there = roblox({ [CROSS_KEYS.roblox]: 'bounce 38 25; flip 6' }), real = globalThis.fetch;
  globalThis.fetch = (url, options) => (String(url).startsWith('https://apis.roblox.com/') ? there.fetch(url, options) : real(url, options));
  t.after(() => { globalThis.fetch = real; });
  const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => [], robloxKey: 'k' });
  await app.ready;
  app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  try {
    const at = `http://127.0.0.1:${app.server.address().port}/tricks`;
    assert.deepEqual((await (await real(at)).json()).games.bounce, { web: [['@bo', 9], ['@Ada', 7]], roblox: [] }, 'under test no turn is taken by itself');
    await app.cross.turn();
    const r = await real(at);
    assert.equal(r.headers.get('cache-control'), 'public, max-age=60');
    assert.deepEqual(await r.json(), { games: {
      bounce: { web: [['@bo', 9], ['@Ada', 7]], roblox: [38, 25] }, flip: { web: [['@bo', 3]], roblox: [6] } } });
    assert.equal(there.items[CROSS_KEYS.web], 'bounce 9 7; flip 3');
    const posted = await real(at, { method: 'POST', body: JSON.stringify({ games: { bounce: { roblox: [999] } } }) });
    assert.notEqual(posted.status, 200, 'a score sent in is not taken');
    assert.deepEqual((await (await real(at)).json()).games.bounce.roblox, [38, 25]);
  } finally { await app.close(); }
});
