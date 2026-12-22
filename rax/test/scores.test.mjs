// 📋 Everyone who has been in rax, on the wrist's scores (scores.mjs, wrist.mjs scoreList).
import test from 'node:test';
import assert from 'node:assert/strict';
import { once, on } from 'node:events';
import { mkdtemp, mkdir, readFile, writeFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { WebSocket } from 'ws';
import { ScoreStore } from '../scores.mjs';
import { Match } from '../match.mjs';
import { scoreList, wristPiece, WRIST_MENU_COLS } from '../wrist.mjs';
import { painter } from '../panel.mjs';
import { screenRows } from '../screen-lod.mjs';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

const scratch = async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-scores-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  return dir;
};

test('a seat\'s kills and deaths are its member\'s, kept after they stand up and after a restart', async (t) => {
  const dir = await scratch(t);
  let now = 1e12;
  const scores = new ScoreStore(dir, { now: () => now, saveMs: 1e9 });
  await scores.load();
  const seat = { kills: 0, deaths: 0 };
  const watcher = { ready: true, handle: null, droneName: 'velvet-vole' };
  const room = { match: { seats: [seat, null] }, members: [{ handle: 'Ada', name: 'amber-ant' }, null], sessions: new Map([[1, watcher]]) };
  scores.tally(room);
  seat.kills = 2; seat.deaths = 1;
  scores.tally(room); scores.tally(room); // (read twice: counted once)
  now += 5000;
  seat.kills = 3;
  scores.tally(room);
  // They stand up, and someone else has the seat: a new seat, a new count.
  room.match.seats[0] = { kills: 1, deaths: 0 };
  room.members[0] = { handle: null, name: 'quiet-quail' };
  scores.tally(room);
  scores.deathsKnown('ada', 40); // (the database's count of a handle's deaths is never under-told)
  assert.deepEqual(scores.rows().map(([name, k, d]) => [name, k, d]), [['@Ada', 3, 40], ['quiet-quail', 1, 0], ['velvet-vole', 0, 0]]);
  await scores.close();
  assert.equal((await readFile(join(dir, 'scores.json'), 'utf8')).includes('@Ada'), true);
  const again = new ScoreStore(dir, { saveMs: 1e9 });
  await again.load();
  assert.deepEqual(again.rows(), scores.rows(), 'the same list after a restart');
  await again.close();
});

test('the shop balance and restored scores never count as new earnings', () => {
  const scores = new ScoreStore(), match = new Match(), who = {handle:'Ada'};
  const room = {match, members:[who]};
  const stats = () => {
    scores.tally(room);
    const {b,k,d} = scores.person(who);
    return [b,k,d];
  };
  const seat = match.seats[0] = {kills:2,deaths:1};
  match.earnBops(seat,8);
  assert.deepEqual(stats(),[8,2,1]);
  // Walk through the shop, buy a pop and go back to the bowl.
  const shop = match.seats[0] = {bops:seat.bops};
  assert.deepEqual(stats(),[8,2,1]);
  shop.bops -= 5;
  const back = match.seats[0] = {bops:shop.bops};
  match.earnBops(back,2);
  assert.equal(back.bops,5);
  assert.deepEqual(stats(),[10,2,1]);
  const restored = match.seats[0] = {kills:2,deaths:1,bops:back.bops,restoredCounts:[2,1,0]};
  assert.deepEqual(stats(),[10,2,1]);
  restored.kills++;
  match.earnBops(restored,1);
  assert.deepEqual(stats(),[11,3,1]);
  assert.deepEqual(stats(),[11,3,1]);
});

test('only valid pairs survive a reload and a saved off setting still owns all lenses', async t => {
  const dir=await scratch(t), id='a'.repeat(64), other='b'.repeat(64);
  await writeFile(join(dir,'scores.json'),JSON.stringify({sunglasses:{
    [id]:'off',[other]:'clear',bogus:'dark'
  }}));
  const scores=new ScoreStore(dir);
  await scores.load();
  assert.deepEqual([...scores.sunglasses],[[id,'off']]);
  assert.equal(scores.keepSunglasses('bogus','blue'),false);
  for(const lens of ['off',null,'invalid']) assert.equal(scores.keepSunglasses(other,lens),false);
  assert.equal(scores.keepSunglasses(other,'orange'),true);
  assert.equal(scores.keepSunglasses(other,'orange'),false);
  assert.equal(scores.keepSunglasses(id,'dark'),true);
  await scores.close();
  const again=new ScoreStore(dir);
  await again.load();
  assert.equal(again.sunglasses.get(id),'dark');
  assert.equal(again.sunglasses.get(other),'orange');
  assert.deepEqual(again.rows(),[]);
  await again.close();
});

test('flower attempts and wins survive reload privately and are idempotent', async t => {
  const dir=await scratch(t), id='a'.repeat(64), other='b'.repeat(64);
  const scores=new ScoreStore(dir);
  await scores.load();
  scores.keepPop(id);
  for (const n of [-1,0,1.2,129,'2',undefined]) assert.equal(scores.recordFlower(id,n,true),false);
  assert.equal(scores.recordFlower(null,1),false);
  assert.equal(scores.recordFlower(id,128),true);
  assert.equal(scores.recordFlower(id,128),false);
  assert.equal(scores.recordFlower(id,128,true),true);
  assert.equal(scores.recordFlower(id,2),true);
  assert.equal(scores.recordFlower(other,33,true),true);
  const revision=scores.revision;
  assert.equal(scores.recordFlower(id,128,true),false);
  assert.equal(scores.revision,revision);
  await scores.close();
  const again=new ScoreStore(dir);
  await again.load();
  assert.deepEqual(again.flowers.get(id),{fought:[2,128],beaten:[128]});
  assert.deepEqual(again.flowers.get(other),{fought:[33],beaten:[33]});
  assert.ok(again.pops.has(id));
  assert.deepEqual(again.rows(),[]);
  await again.close();
});

test('malformed flower records cannot introduce other identities or flowers', async t => {
  const dir=await scratch(t), id='f'.repeat(64);
  await writeFile(join(dir,'scores.json'),JSON.stringify({flowers:{
    [id]:{fought:[-1,5,'5',null,5,129],beaten:[2,0,2,7.5]},bogus:{fought:[1]},
    ['c'.repeat(64)]:{fought:'1',beaten:null}
  }}));
  const scores=new ScoreStore(dir);
  await scores.load();
  assert.deepEqual([...scores.flowers],[[id,{fought:[2,5],beaten:[2]}]]);
  await scores.close();
});

test('who came before the scores were kept is filled in once, from the geography and the walks', async (t) => {
  const dir = await scratch(t), walks = join(dir, 'walks');
  await mkdir(walks);
  await writeFile(join(walks, '2026-11-20.jsonl'), [
    { t: 100000, e: 'enter', v: 'a', room: 'lobby' },
    { t: 200000, e: 'who', v: 'a', seat: 0, handle: 'bea', drone: 'bold-bee' },
    { t: 300000, e: 'who', v: 'b', seat: -1, drone: 'calm-cat' },
    { t: 400000, e: 'control', v: 'c', handle: 'never-a-who' },
  ].map((row) => JSON.stringify(row)).join('\n') + '\n{torn');
  const geography = { homes: { dee: { at: 50000 } }, rests: { bea: { at: 900000 }, eve: { at: 700000 } } };
  const scores = new ScoreStore(dir, { saveMs: 1e9 });
  await scores.load();
  scores.count({ handle: 'eve' }, 4, 0, 800000);
  assert.equal(await scores.backfill({ geography, walks }), 3);
  assert.deepEqual(scores.rows(), [['@eve', 4, 0, 800000], ['@bea', 0, 0, 900000], ['calm-cat', 0, 0, 300000], ['@dee', 0, 0, 50000]],
    'most kills first, then whoever was here last; nobody is left out for having no score');
  assert.equal(await scores.backfill({ geography: { rests: { zed: { at: 1 } } }, walks }), 0, 'only once');
  await scores.close();
});

test('the list is everyone the server keeps with this room\'s bodies laid over it', () => {
  const kept = [['@ada', 9, 2, 50], ['@bea', 0, 0, 90], ['calm-cat', 0, 0, 30]];
  const here = [{ name: '@Bea', k: 1, d: 3, color: 0xff00ff, own: true }, { name: 'guest', k: 0, d: 0, color: 1 }, { name: 'guest', k: 0, d: 1, color: 2 }];
  const rows = scoreList(kept, here);
  assert.deepEqual(rows.map((r) => r.name), ['@ada', '@Bea', 'guest', 'guest', 'calm-cat']);
  assert.deepEqual(rows[1], { name: '@Bea', k: 1, d: 3, at: Infinity, color: 0xff00ff, own: true });
  assert.deepEqual(scoreList(null, here.slice(0, 1)).map((r) => r.name), ['@Bea'], 'a server that keeps none: the room alone');
});

test('the wrist shows them a page at a time, and nobody is cut from the list', () => {
  const piece = wristPiece();
  const all = Array.from({ length: 23 }, (_, i) => ({ name: `@person-${i}`, k: 23 - i, d: 0 }));
  piece.set({ items: [{ id: 'scores', label: 'scores' }], tab: 'scores', scores: all, scoresOf: 'rax', lifetimeDeaths: 7 });
  piece.boot();
  const g = painter(WRIST_MENU_COLS, screenRows(WRIST_MENU_COLS)), write = g.write;
  let labels = [];
  g.write = (label, at) => { labels.push(label); return write(label, at); };
  const page = (n) => { labels = []; const before = piece.sig(); piece.set({ scorePage: n }); piece.paint(g); return { names: labels.filter((l) => l.startsWith('@')), changed: piece.sig() !== before }; };
  const first = page(0), per = first.names.length, pages = Math.ceil(all.length / per);
  assert.ok(per >= 1 && pages > 1);
  assert.ok(labels.includes(`rax 1/${pages}`), 'the page and how many there are, beside the heading');
  const seen = [...first.names];
  for (let n = 1; n < pages; n++) { const next = page(n); assert.ok(next.changed, 'a turned page is another picture'); seen.push(...next.names); }
  assert.deepEqual(seen, all.map((r) => r.name), 'every one of them is on some page, in order');
  assert.deepEqual(page(pages).names, first.names, 'past the last page is the first');
});

test('a screen that asks is told everyone who has been here, itself among them', async (t) => {
  const dir = await scratch(t);
  await writeFile(join(dir, 'scores.json'), JSON.stringify({ v: 1, backfilled: 1, people: { old: { name: '@old', k: 5, d: 1, at: 1000 } } }));
  const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => [] });
  await app.ready;
  app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?room=lobby&protocol=${PROTOCOL}`);
  const messages = on(ws, 'message', { signal: AbortSignal.timeout(8000) });
  const message = async (type, predicate = () => true) => {
    for (;;) {
      const { value: [raw] } = await messages.next(), m = JSON.parse(raw);
      if (m.type === type && predicate(m)) return m;
    }
  };
  try {
    await message('welcome');
    ws.send(JSON.stringify({ type: 'identity' }));
    const me = (await message('presence', (m) => m.self?.name)).self.name;
    let rows = [];
    for (let i = 0; i < 40 && !rows.some(([name]) => name === me); i++) {
      await new Promise((r) => setTimeout(r, 1050)); // (no more than once a second to a screen; the room is looked over once a second)
      ws.send(JSON.stringify({ type: 'scores' }));
      rows = (await message('scores')).rows;
    }
    assert.deepEqual(rows[0], ['@old', 5, 1, 1000], 'someone who is not here, from before the restart');
    assert.deepEqual(rows.find(([name]) => name === me)?.slice(0, 3), [me, 0, 0], 'a guest here with no score, at zero');
  } finally { await messages.return(); ws.terminate(); await app.close(); }
});

test('the jungle medallion belongs to one identity across restarts and stays off public scores', async t => {
  const dir=await scratch(t), id='a'.repeat(64), other='b'.repeat(64);
  const scores=new ScoreStore(dir);
  await scores.load();
  assert.equal(scores.keepMedallion(null),false);
  assert.equal(scores.keepMedallion('@runner'),false);
  assert.equal(scores.keepMedallion(id),true);
  assert.equal(scores.keepMedallion(id),false);
  await scores.close();
  const again=new ScoreStore(dir);
  await again.load();
  assert.ok(again.medallions.has(id));
  assert.ok(!again.medallions.has(other));
  assert.equal(again.keepMedallion(id),false);
  assert.deepEqual(again.rows(),[]);
  await again.close();
});
