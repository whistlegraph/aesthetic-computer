// 🧊 The bowl paint's checkpoint (bowl-paint-store.mjs): the same JSON as ever, gathered without writing every tile out
// again, and its encoding spread over turns of the loop so a washed painting does not hold the game's thread.
import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { gunzipSync } from 'node:zlib';
import { BowlPaintStore } from '../bowl-paint-store.mjs';

function painted(store, ids) {
  let rev = store.map.revision;
  for (const id of ids) {
    const rgba = new Uint32Array(1024), bytes = new Uint8Array(rgba.buffer);
    for (let i = 0; i < 1024; i++) if ((i * 7 + id) % 3) rgba[i] = (0xff000000 | ((id * 2654435761 + i * 40503) >>> 8)) >>> 0;
    store.map.install(id, { rev: ++rev, bytes });
  }
}

test('the checkpoint is the JSON it always was, byte for byte, with an escaped row where a text needs one', async () => {
  const store = new BowlPaintStore();
  painted(store, [0, 3, 4, 900, 2115]);
  const plain = Array.from(store.map.tiles.keys(), id => store.map.packet(id));
  assert.equal(store.rows().toString('latin1'), JSON.stringify(plain));
  // A page's own text for a tile may carry what base64 does not: it is kept as sent, and escaped as JSON escapes it.
  const [, , text] = store.map.packet(3);
  const spaced = text.slice(0, 8) + '\n' + text.slice(8);
  assert.ok(store.map.apply([7, store.map.revision + 1, spaced]), 'the room takes a text with a line break in it');
  const rows = Array.from(store.map.tiles.keys(), id => store.map.packet(id));
  assert.equal(store.rows().toString('latin1'), JSON.stringify(rows));
  assert.equal(store.rows().toString('latin1'), JSON.stringify(rows), 'and again, from what it remembered of each row');
  assert.deepEqual(JSON.parse(gunzipSync(await store.snapshot().bytes)), rows);
});

test('a checkpoint’s tiles are encoded a little at a time, the loop turning between, and it loads back as it was', async t => {
  const directory = await mkdtemp(join(tmpdir(), 'rax-paint-'));
  t.after(() => rm(directory, { recursive: true, force: true }));
  const store = new BowlPaintStore(directory);
  await store.load();
  painted(store, Array.from({ length: 200 }, (_, i) => i * 10));
  assert.ok([...store.map.tiles.values()].every(tile => !tile.encoded), 'nothing is encoded until something asks');
  let turns = 0, counting = true;
  const turn = () => { if (counting) { turns++; setImmediate(turn); } };
  setImmediate(turn);
  await store.encodeSpread(0); // (no budget at all: a turn of the loop after every tile)
  counting = false;
  assert.ok(turns >= 100, `the loop turned while it worked (${turns} times)`);
  assert.ok([...store.map.tiles.values()].every(tile => tile.encoded));
  await store.save();
  const back = new BowlPaintStore(directory);
  await back.load();
  assert.equal(back.map.tiles.size, 200);
  for (const [id, tile] of store.map.tiles) assert.deepEqual(back.map.tiles.get(id).bytes, tile.bytes, 'tile ' + id);
});
