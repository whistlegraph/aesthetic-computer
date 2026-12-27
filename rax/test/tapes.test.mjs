import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, rm, readFile, readdir } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { gunzipSync } from 'node:zlib';
import { createTapes, EVERY } from '../tapes.mjs';

// 📼 A game is kept whole: from its first wave to the last body down, the room's own snapshots.
test('a game is taped from its first wave to its end, and listed', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-tapes-'));
  try {
    const tapes = createTapes({ directory: dir });
    await tapes.ready();
    const match = { waves: true, wave: 0, tick: 0, tapeObjects: [{ id: 'test-item', x: 0, z: 1, item: 'shoot', geometry: { boxes: [] } }] }, members = [{ handle: 'jeffrey' }, null, { name: 'quartz-crab' }];
    const tick = () => { match.tick++; tapes.frame('origin', match, JSON.stringify({ tick: match.tick, wave: match.wave }), members, [{ id: 2, x: match.tick, y: 2, z: 3 }]); };
    for (let k = 0; k < 10; k++) tick();
    assert.deepEqual(tapes.running(), [], 'nothing before a wave flies');
    match.wave = 1; for (let k = 0; k < 40; k++) tick();
    match.wave = 2; for (let k = 0; k < 20; k++) tick();
    assert.deepEqual(tapes.running(), ['origin']);
    match.wave = 0; tick();
    await tapes.close();
    const files = (await readdir(dir)).filter((f) => f.endsWith('.jsonl.gz'));
    assert.equal(files.length, 1);
    const lines = gunzipSync(await readFile(join(dir, files[0]))).toString().trim().split('\n').map((l) => JSON.parse(l));
    assert.equal(lines[0].tape, 1);
    assert.equal(lines[0].room, 'origin');
    assert.equal(lines.length - 1, 60 / EVERY, 'every other tick of the sixty');
    assert.equal(lines[1].wave, 1);
    assert.equal(lines[1].objects[0].id, 'test-item');
    assert.equal(lines.filter(line => line.objects).length, 1);
    assert.equal(lines.at(-1).balls[0].x, lines.at(-1).tick);
    const [listed] = (await readFile(join(dir, 'index.jsonl'), 'utf8')).trim().split('\n').map((l) => JSON.parse(l));
    assert.equal(listed.file, files[0]);
    assert.equal(listed.wave, 2);
    assert.deepEqual(listed.players, ['@jeffrey', 'quartz-crab']);
    // A room with no waves is never taped.
    const quiet = createTapes({ directory: dir });
    await quiet.ready();
    quiet.frame('lobby', { waves: false, wave: 3, tick: 2 }, '{}', []);
    assert.deepEqual(quiet.running(), []);
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
});

test('kept games are listed newest first, and only a tape by its own name is opened', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-tapes-'));
  try {
    const tapes = createTapes({ directory: dir });
    await tapes.ready();
    const play = async (room) => { const match = { waves: true, wave: 1, tick: 0 }; for (let k = 0; k < 6; k++) { match.tick++; tapes.frame(room, match, '{"tick":' + match.tick + ',"players":[]}', []); } match.wave = 0; match.tick++; tapes.frame(room, match, '{}', []); await tapes.close(); };
    await play('origin'); await new Promise((ok) => setTimeout(ok, 5)); await play('origin');
    const list = await tapes.list();
    assert.equal(list.length, 2);
    assert.ok(list[0].started >= list[1].started, 'newest first');
    assert.equal(tapes.open('../../etc/passwd'), null);
    assert.equal(tapes.open('index.jsonl'), null);
    const stream = tapes.open(list[0].file);
    assert.ok(stream);
    const chunks = []; for await (const c of stream) chunks.push(c);
    assert.ok(gunzipSync(Buffer.concat(chunks)).toString().startsWith('{"tape":1'));
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
});

test('a co-op zombies game is taped by its own wave clock, until its room closes', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-tapes-'));
  try {
    const tapes = createTapes({ directory: dir });
    await tapes.ready();
    const match = { waves: false, wave: 0, tick: 0, survival: { wave: 0 } };
    const tick = () => { match.tick++; tapes.frame('foundry-zombies', match, JSON.stringify({ tick: match.tick, survival: match.survival }), [{ handle: 'jeffrey' }]); };
    tick();
    assert.deepEqual(tapes.running(), []);
    match.survival.wave = 1; tick(); tick();
    match.survival.wave = 2; tick(); tick();
    assert.deepEqual(tapes.running(), ['foundry-zombies']);
    await tapes.end('foundry-zombies');
    const [listed] = await tapes.list();
    assert.equal(listed.wave, 2);
    assert.equal(listed.room, 'foundry-zombies');
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
});

// 🧍 Between two of its frames a tape keeps where each body stood and looked, and it says how the origin stood.
test('a tape keeps each body on the tick between its frames, and the origin\'s mode', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-tapes-'));
  try {
    const tapes = createTapes({ directory: dir, origin: () => 'ice' });
    await tapes.ready();
    const body = { alive: true, x: 0, y: 1.7, z: 0, yaw: 0, pitch: 0 }, match = { waves: true, wave: 1, tick: 0, seats: [{ player: body }, null, { player: { alive: false } }] };
    for (let k = 0; k < 9; k++) { match.tick++; body.x = match.tick / 3; body.yaw = match.tick * 2; tapes.frame('room', match, JSON.stringify({ tick: match.tick })); }
    await tapes.close();
    const file = (await readdir(dir)).find((f) => f.endsWith('.jsonl.gz'));
    const [head, ...lines] = gunzipSync(await readFile(join(dir, file))).toString().trim().split('\n').map((l) => JSON.parse(l));
    assert.equal(head.origin, 'ice');
    assert.deepEqual(lines.map((l) => l.tick), [2, 4, 6, 8]);
    assert.deepEqual(lines[1].mid, [[1, 1.7, 0, 6, 0], 0, 0], 'tick 3, to a millimetre');
  } finally { await rm(dir, { recursive: true, force: true }); }
});
