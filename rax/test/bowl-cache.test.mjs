import test from 'node:test';
import assert from 'node:assert/strict';
import { gunzipSync } from 'node:zlib';
import { regionCache } from '../bowl-cache.mjs';
import { BowlPaintStore } from '../bowl-paint-store.mjs';
import { BOWL_SIZE, PAINT_TILE, keyOf } from '../bowl-paint.mjs';
import { loadBowl, openBowl, pageOf } from '../bowl-stream.mjs';
import { BowlUploads } from '../bowl-texture.mjs';

const snapshot = '/bowl-paint/boot/1/';
const centre = keyOf(512,512), index = pageOf(centre);
const page = [index, 1, 1], base = 'https://example.org/rax' + snapshot;
const region = () => new Map([[centre, {rev:1, bytes:new Uint8Array(PAINT_TILE ** 2 * 4)}]]);

test('only intact, current, authoritative regions can supply a cache hit', () => {
  let saved;
  const cache = regionCache(null, record => saved = structuredClone(record));
  const invalid = region();
  for (const rev of [-1, 0, 2]) {
    invalid.get(centre).rev = rev;
    cache.write(page, invalid);
  }
  cache.commit(base);
  assert.equal(saved, undefined);
  cache.write(page, region());
  cache.commit(base);

  const read = (record = saved, source = base, offer = page) =>
    regionCache(record, assert.fail).read(source, offer);
  assert.deepEqual(read().tiles, region());
  assert.ok(read(saved,base,[index,2,1,1,1,1]), 'a patch can use the named base');
  assert.equal(read(saved,base,[index,2,1]), undefined, 'a full replacement requires a new page');
  assert.equal(read(saved,base,[index,1,2]), undefined);
  assert.equal(read({...saved,expires:0}), undefined);
  for (const source of [base.replace('boot','restart'),base.replace('/1/','/2/'),base.replace('org','net')])
    assert.equal(read(saved,source), undefined);
  for (const damage of [
    tiles => tiles.get(centre).bytes[133] ^= 1,
    tiles => tiles.get(centre).bytes = new Uint8Array(12),
    tiles => tiles.get(centre).rev = 0,
    tiles => { const tile = tiles.get(centre); tiles.clear(); tiles.set(0, tile); },
  ]) {
    const copy = structuredClone(saved);
    damage(copy.pages.get(index).tiles);
    assert.equal(read(copy), undefined);
  }
});

test('a warm bowl skips HTTP and uploads once, then accepts consecutive patches without caching local ink', async t => {
  const store = new BowlPaintStore(), room = store.map;
  for (let col=0; col<32; col++) for (let row=9; row<20; row++)
    room.pixel(col*32, row*32, 0x1155ee, 245);
  room.finish();
  const calls = [], messages = [];
  let saved, writes = 0;
  const socket = {readyState:1, url:'wss://example.org/rax/play', send:raw=>messages.push(JSON.parse(raw))};
  t.mock.method(globalThis, 'fetch', async url => {
    const path = url.href.slice(base.length);
    calls.push(path);
    const [name, group, version, since, revision] = path.split('/');
    const part = name === 'preview' ? store.preview()
      : store.page(+group, +(revision || version), +(since || 0));
    return new Response(gunzipSync(await part.bytes));
  });
  async function join(predict = false) {
    calls.length = messages.length = 0;
    const offer = {snapshot:snapshot + room.revision, pages:store.manifest()};
    const paint = openBowl(null, offer.snapshot);
    const cache = regionCache(structuredClone(saved), record => {
      writes++;
      saved = structuredClone(record);
    });
    const gpu = new BowlUploads(true);
    gpu.update(paint, assert.fail);
    if (predict) {
      paint.lastAt = 0;
      paint.pixel(512,512,0xff2288,255);
      paint.finish();
    }
    await loadBowl(socket,paint,offer,new AbortController().signal,false,Promise.resolve(cache));
    assert.equal(messages.at(-1).type,'bowl-restored');
    assert.equal(paint.restoredThrough,room.revision);
    assert.equal(messages[0].platform,false);
    if (predict) {
      assert.ok(paint.tiles.get(centre).rev < 0);
      assert.deepEqual(saved.pages.get(index).tiles.get(centre).bytes, room.tiles.get(centre).bytes);
      paint.expire(Infinity);
    }
    assert.equal(paint.tiles.size, room.tiles.size);
    for (const [id, tile] of room.tiles) assert.deepEqual(paint.tiles.get(id).bytes,tile.bytes);
    if (!calls.length) {
      const uploads = [];
      gpu.update(paint,(x,y,bytes,width)=>uploads.push(width));
      assert.deepEqual(uploads,[BOWL_SIZE]);
      assert.equal(paint.detail,undefined);
    }
  }
  await join();
  assert.equal(calls.length,store.manifest().length + 1);
  await join();
  assert.deepEqual(calls,[]);
  assert.equal(writes,1,'a cache hit never rewrites the painting');
  for (const color of [0xfab214,0x9811bb]) {
    room.pixel(512,512,color,255);
    room.finish();
    await join(true);
    assert.deepEqual(calls,['page/'+index+'/since/1/'+room.revision]);
    await join();
    assert.deepEqual(calls,[]);
  }
  saved.pages.get(index).tiles.get(centre).bytes[77] ^= 1;
  await join();
  assert.deepEqual(calls,['preview/3','page/'+index+'/1','page/'+index+'/since/1/3']);
  await join();
  assert.deepEqual(calls,[]);
});

test('a cancelled disk read cannot replace a live mark or acknowledge an old room', async () => {
  const messages = [], abort = new AbortController();
  const socket = {url:'wss://example.org/rax/play',readyState:1,send:raw=>messages.push(JSON.parse(raw))};
  const offer = {snapshot:snapshot+'1',pages:[page]};
  const paint = openBowl(null,offer.snapshot);
  let release;
  const pending = new Promise(resolve => { release = resolve; });
  const loading = loadBowl(socket,paint,offer,abort.signal,true,pending);
  abort.abort();
  release({read:assert.fail});
  await loading;
  assert.deepEqual(messages.map(m=>m.type),['bowl-wash-ready']);
  assert.equal(paint.tiles.size,0);
  let record;
  const cache = regionCache(null, data=>record=data);
  cache.write(page,region());
  cache.commit(base);
  const live = {rev:2, bytes:new Uint8Array(PAINT_TILE ** 2 * 4).fill(200)};
  paint.install(centre, live);
  await loadBowl(socket,paint,offer,new AbortController().signal,true,Promise.resolve(regionCache(record,assert.fail)));
  assert.equal(paint.tiles.get(centre),live);
  assert.equal(paint.revision,2);
});
