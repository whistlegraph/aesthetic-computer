import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, readFile, rm, writeFile, appendFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { wireKeep } from '../wire-keep.mjs';

test('wire rows and late clocks come back after a restart, and the files stay bounded', async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-wire-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  let now = 1_000_000_000;
  const open = () => wireKeep(join(dir, 'wire'), { most: 10, now: () => now });
  const first = open();
  assert.deepEqual(first.load(), { rows: [], loop: [] });
  for (let i = 0; i < 4; i++) first.add({ at: now + i, session: 'aaaaaa', ws: 300 + i });
  first.add({ at: now + 2, gap: 150, own: 3 });
  await first.flush();
  first.add({ at: now + 9, session: 'bbbbbb', ws: 1 }); // (still waiting when the process is stopped)
  first.close();
  // A hard stop can cut the last line short: it is passed over.
  await appendFile(join(dir, 'wire', 'wire-pace.jsonl'), '{"at":1000000010,"sess');
  const second = open(), was = second.load();
  assert.deepEqual(was.rows.map((r) => r.ws), [300, 301, 302, 303, 1]);
  assert.deepEqual(was.loop, [{ at: now + 2, gap: 150, own: 3 }]);
  // Past `most` lines the file turns over: the older one is still read, the pair never holds more than twice that.
  for (let round = 0; round < 4; round++) {
    for (let i = 0; i < 6; i++) second.add({ at: now + 100 + round * 10 + i, session: 'cccccc', ws: round * 10 + i });
    await second.flush();
  }
  const count = async (name) => (await readFile(join(dir, 'wire', name), 'utf8')).split('\n').filter(Boolean).length;
  assert.ok(await count('wire-pace.jsonl') <= 16 && await count('wire-pace.jsonl.1') <= 16);
  const third = open().load();
  assert.equal(third.rows.length, 10);
  assert.equal(third.rows.at(-1).ws, 35);
  // What is older than the keep is left behind.
  now += 25 * 60 * 60 * 1000;
  assert.deepEqual(open().load(), { rows: [], loop: [] });
  // No state directory: nothing is kept and nothing fails.
  const none = wireKeep(undefined);
  none.add({ at: 1, session: 'x' }); await none.flush(); none.close();
  assert.deepEqual(none.load(), { rows: [], loop: [] });
  void writeFile;
});
