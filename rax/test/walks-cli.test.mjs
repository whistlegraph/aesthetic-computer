import test from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { mkdtemp, mkdir, writeFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { deflateRawSync } from 'node:zlib';

test('one visit spanning midnight skips unrelated motion and keeps both ends within budget', async (t) => {
  const root = await mkdtemp(join(tmpdir(), 'rax-reader-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const dir = join(root, 'walks');
  await mkdir(dir);
  const run = (...args) =>
    JSON.parse(
      execFileSync(
        process.execPath,
        ['--max-old-space-size=64', fileURLToPath(new URL('../walks-cli.mjs', import.meta.url)), ...args],
        { env: { ...process.env, RAX_STATE_DIR: root } },
      ),
    );
  const midnight = Math.floor(Date.now() / 86400000) * 86400000 - 86400000;
  const id = 'abcde123';
  const file = (at, ext) => join(dir, new Date(at).toISOString().slice(0, 10) + '.' + ext);
  function frame(at, other = false) {
    const head = Buffer.alloc(22);
    const body = other
      ? Buffer.from([255])
      : deflateRawSync(Buffer.from(Array(5).fill([2, 0, 0, 0, 0]).flat()));
    head.writeUInt32LE(18 + body.length);
    head.write(other ? 'ffffffff' : id, 4);
    head.writeDoubleLE(at, 12);
    head.writeUInt16LE(5, 20);
    return Buffer.concat([head, body]);
  }
  for (const at of [midnight - 300, midnight]) {
    await writeFile(
      file(at, 'jsonl'),
      JSON.stringify({ t: at, v: id, e: at === midnight ? 'leave' : 'enter', room: 'origin' }),
    );
    await writeFile(file(at, 'motion'), Buffer.concat([frame(at, true), frame(at), Buffer.alloc(3)]));
  }
  const full = run('--path', id);
  assert.equal(full.ticks, 10);
  assert.ok(Math.abs(full.distance - 0.012) < 1e-9);
  const result = run('--json', '--visit', id, '--points', '3');
  assert.equal(result.path.length, 3);
  assert.equal(result.path[0][0], full.path[0].t);
  assert.equal(result.path.at(-1)[0], full.path.at(-1).t);
  assert.equal(result.ticks, 10);
  assert.equal(run('--json', '--hours', '72').visits[0].ticks, 10);
  assert.equal(run('--json', '--audience').measuredConnections, 0);
  const fold = run('--summary', '--hours', '72', '--house', 'jeffrey');
  assert.equal(fold.weeks.length, 1);
  assert.deepEqual(fold.house, ['@jeffrey']);
  assert.deepEqual(fold.weeks[0].handles, { came: 0, walking: 0, minutes: 0 });
});

test('a million ticks fit in a 64 MiB heap for both listing and sampling', async (t) => {
  const root = await mkdtemp(join(tmpdir(), 'rax-long-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const dir = join(root, 'walks');
  await mkdir(dir);
  const start = Date.now() - 6 * 3600000;
  const file = join(dir, new Date(start).toISOString().slice(0, 10));
  const id = '1234acbd';
  await writeFile(file + '.jsonl', JSON.stringify({ t: start, v: id, e: 'enter', room: 'origin' }));
  const body = deflateRawSync(Buffer.alloc(120 * 5));
  const frame = Buffer.alloc(22 + body.length);
  frame.writeUInt32LE(18 + body.length);
  frame.write(id, 4);
  frame.writeUInt16LE(120, 20);
  body.copy(frame, 22);
  const day = Buffer.alloc(frame.length * 9000);
  for (let i = 0; i < 9000; i++) {
    frame.writeDoubleLE(start + 2000 * i, 12);
    frame.copy(day, i * frame.length);
  }
  await writeFile(file + '.motion', day);
  const run = (...args) =>
    JSON.parse(
      execFileSync(
        process.execPath,
        [
          '--max-old-space-size=64',
          fileURLToPath(new URL('../walks-cli.mjs', import.meta.url)),
          '--json',
          ...args,
        ],
        { env: { ...process.env, RAX_STATE_DIR: root } },
      ),
    );
  const result = run('--visit', id, '--points', '2');
  assert.equal(result.path.length, 2);
  assert.equal(result.ticks, 1080000);
  assert.equal(run().visits[0].ticks, result.ticks);
});
