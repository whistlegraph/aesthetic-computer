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
    const match = { waves: true, wave: 0, tick: 0 }, members = [{ handle: 'jeffrey' }, null, { name: 'quartz-crab' }];
    const tick = () => { match.tick++; tapes.frame('origin', match, JSON.stringify({ tick: match.tick, wave: match.wave }), members); };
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
