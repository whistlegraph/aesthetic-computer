import test from 'node:test';
import assert from 'node:assert/strict';
import { gunzipSync } from 'node:zlib';
import { BowlPaint, LocalBowlPaint, BOWL_SIZE, PAINT_TILE, PAINT_TILES, paintSlot, keyOf } from '../bowl-paint.mjs';
import { BowlPaintStore } from '../bowl-paint-store.mjs';
import { openBowl, loadBowl, packPage, unpackPage, showPreview, pageOf, pageTiles, nextRegion, bowlFocus, mergeRegion, PAGE_COUNT } from '../bowl-stream.mjs';
import { BowlUploads, canvasInk } from '../bowl-texture.mjs';
import { paintScale } from '../bowl-surface.mjs';

test('regions cover every tile once, including both sides of the walkway seam', () => {
  const all = pageTiles.flat();
  assert.equal(all.length, PAINT_TILES);
  assert.equal(new Set(all).size, PAINT_TILES);
  for (const [page, ids] of pageTiles.entries())
    for (const id of ids) assert.equal(pageOf(id), page);
  assert.equal(pageOf(keyOf(0,512)), pageOf(keyOf(-1,512)));
  assert.equal(pageOf(keyOf(511,511)), pageOf(keyOf(512,512)));
});

test('the next region follows the sight over the bank, the landing, and a turn', () => {
  const queue = pageTiles.map((_, i) => [i, 1, 1]);
  const eye = {x:0, y:5, z:0};
  const ray = {x:1, y:-.25, z:0};
  const gaze = bowlFocus(eye, ray);
  assert.ok(gaze.x > 10 && gaze.x < 14, 'the bank catches a ray that would miss a flat floor');
  const byX = x => pageOf(keyOf(Math.floor(512+x*paintScale(Math.abs(x))*1024/28),512));
  const first = [nextRegion(queue, gaze)[0], nextRegion(queue, gaze)[0]];
  assert.deepEqual(new Set(first), new Set([byX(0), byX(gaze.x)]));
  const turned = bowlFocus(eye, {...ray, x:-1});
  assert.equal(nextRegion(queue, turned)[0], byX(turned.x));
  assert.equal(queue.length, PAGE_COUNT-3);
  const tip = {x:-5, z:0};
  const brush = bowlFocus(eye, ray, eye, tip);
  assert.equal(nextRegion(queue,brush)[0],byX(tip.x));
  assert.deepEqual(bowlFocus(eye,ray,eye,{...tip,air:true}),gaze);
});

test('a sharpening region uses the preview only for display and fresh ink wins immediately', () => {
  const paint = new LocalBowlPaint(), gpu = new BowlUploads(true);
  const x = 512, y = 512, id = keyOf(x,y), page = pageOf(id);
  const swatch = (rev, r) => ({rev, bytes:new Uint8Array(new Uint32Array(1024).fill(0xff000000+r).buffer)});
  paint.tiles.set(id, swatch(0,20));
  paint.detail = {arrived:new Float64Array(PAGE_COUNT).fill(Infinity), tiles:new Map()};
  const writes = [], rgb = new Float32Array(4);
  const sample = (time, px = x) => {
    gpu.update(paint,(x,y,bytes) => writes.push(bytes),time);
    const key = keyOf(px,y);
    canvasInk(rgb,gpu.uniforms,paint,key,px,y,paint.tiles.get(key).bytes,(px & 31)*4);
    return rgb[0];
  };
  const edge = keyOf(x+95,y);
  paint.tiles.set(edge,swatch(0,20));
  mergeRegion(paint,page,new Map([[id,swatch(1,200)],[edge,swatch(1,200)]]),100);
  assert.equal(paint.tiles.get(id).bytes[0],200);
  assert.equal(sample(100),20);
  assert.equal(writes[1][0],20);
  writes.length = 0;
  const halfway = sample(290);
  assert.ok(halfway > 20 && halfway < 200);
  assert.equal(sample(490),200);
  assert.ok(sample(490,x+95) < 25,'no hard seam at the edge of a missing neighbour');
  assert.equal(writes.length,0);
  paint.install(edge,swatch(2,252));
  assert.equal(sample(500,x+95),252);
  assert.equal(writes[0],writes[1], 'both texture halves contain the fresh stroke');
  paint.detail.finished = 510;
  assert.equal(sample(900),200);
  assert.equal(paint.detail,null);
});

test('paint pages keep every RGBA byte, walkway ID and revision and reject partial data', () => {
  const tile = rev => ({rev, bytes: Uint8Array.from({length: 4096}, (_, i) => ((i >> 2) * 73 + (i & 3) * 41 + rev) & 255)});
  const rows = [[0, tile(2 ** 34)], [keyOf(-1, 1), tile(123)]];
  const packed = packPage(rows);
  const page = [0, 2 ** 34, 2];
  assert.deepEqual(unpackPage(packed, page), new Map(rows));
  assert.throws(() => unpackPage(packed.slice(1), page), /Incomplete/);
  assert.throws(() => unpackPage(packPage(rows.slice(0, 1)), page), /Incomplete/);
  assert.throws(() => unpackPage(packPage([rows[0], rows[0]]), page), /Invalid/);
  assert.throws(() => unpackPage(packed, [1, 1, 2]), /Invalid/);
  assert.throws(() => unpackPage(packed, [0, 2 ** 34 + 1, 2]), /Stale/);
  const last = PAINT_TILES - 1;
  const outer = [[last, tile(127)]];
  assert.deepEqual(unpackPage(packPage(outer), [pageOf(last), 127, 1]), new Map(outer));
});

test('only the modified page changes, including marks drawn after the manifest', async () => {
  const store = new BowlPaintStore();
  const room = store.map;
  room.pixel(1, 1, 0xf07733, 238);
  room.pixel(40, 0, 0x81c805, 255);
  room.finish();
  const plan = store.manifest();
  assert.deepEqual(plan, [[0, 1, 1], [1, 1, 1]]);
  const first = store.page(0), second = store.page(1);
  room.pixel(-1, 0, 0x0160f4, 176);
  room.finish();
  assert.deepEqual(store.manifest(), [[0, 2, 2], [1, 1, 1]]);
  assert.notEqual(store.page(0), first);
  assert.equal(store.page(1), second);
  const newer = unpackPage(gunzipSync(await store.page(0).bytes), plan[0]);
  assert.equal(newer.size, 2);
  assert.deepEqual(newer.get(keyOf(-1,0)).bytes, room.tiles.get(keyOf(-1,0)).bytes);
  assert.equal(unpackPage(gunzipSync(await first.bytes), plan[0]).size, 1);
  room.clear();
  assert.deepEqual(store.manifest(), []);
  assert.equal(store.page(0), null);
  assert.ok(gunzipSync(await store.preview().bytes).every(v => !v));
});

test('small edits reuse one exact base, including added tiles, and a damaged patch falls back to a complete region', async t => {
  const store = new BowlPaintStore(), room = store.map, requests = [];
  const socket = {readyState:1,url:'ws://localhost/rax/play',send(){}};
  const snapshot = () => '/bowl-paint/boot/1/'+room.revision;
  const index = pageOf(keyOf(512,512));
  let corrupt = false;
  t.mock.method(globalThis,'fetch',async address => {
    const path = address.pathname.split('/page/')[1].split('/');
    const since = path.length===4 ? Number(path[2]) : 0;
    const version = Number(path.at(-1));
    requests.push([version,since]);
    if (corrupt && since) return new Response('short');
    const page = store.page(index, version, since);
    return new Response(gunzipSync(await page.bytes));
  });
  async function join(previous) {
    requests.length = 0;
    const view = openBowl(previous,snapshot());
    await loadBowl(socket,view,{snapshot:snapshot(),pages:store.manifest()},new AbortController().signal);
    assert.equal(view.restoredThrough,room.revision);
    assert.equal(view.tiles.size,room.tiles.size);
    for(const [id,tile] of room.tiles) assert.deepEqual(view.tiles.get(id).bytes,tile.bytes);
    return view;
  }
  for (let col=13; col<17; col++) for (let row=13; row<15; row++)
    room.pixel(col*32,row*32,0x320ca0,255);
  room.finish();
  const warm = await join();
  const base = store.page(index);
  room.pixel(13*32,13*32,0xff3399,255);
  room.pixel(512,512,0x70bc5b,255);
  room.finish();
  assert.deepEqual(store.manifest(), [[index,2,9,1,8,2]]);
  await join(warm);
  assert.deepEqual(requests,[[2,1]],'an in-memory base needs just the changed tiles');
  await join();
  assert.deepEqual(requests,[[1,0],[2,1]],'a fresh viewer can combine both parts');
  room.pixel(512,512,0xffffff,255);
  room.finish();
  assert.deepEqual(store.manifest(), [[index,3,9,1,8,2]]);
  assert.equal(store.page(index,1),base);
  assert.equal(store.page(index,3,2),null,'a patch always names its real base');
  corrupt = true;
  await join();
  assert.deepEqual(requests,[[1,0],[3,1],[3,1],[3,0]]);
  assert.deepEqual(store.manifest(),[[index,3,9]]);
  room.clear();
  assert.equal(store.page(index,1),null,'a scrub invalidates the old base');
  assert.equal(store.page(index,3,1),null,'a scrub invalidates the patch');
});

test('the preview preserves thin colours, live edits and pending sprays until the original pixels arrive', async () => {
  const store = new BowlPaintStore(), room = store.map;
  room.pixel(0, 0, 0xff2020, 255);
  room.pixel(0, -32, 0x3344bb, 255);
  room.pixel(-32, 0, 0x00ff00, 255);
  room.finish();
  const offer = store.preview(), page = store.page(0);
  const paint = openBowl(null, '/bowl-paint/boot/1/1');
  room.pixel(0, 0, 0x3355ee, 255);
  room.finish();
  paint.apply(room.packet(0));
  const data = gunzipSync(await offer.bytes);
  assert.throws(() => showPreview(paint, data.subarray(1)), /Incomplete/);
  showPreview(paint, data);
  const pending = keyOf(0,-32);
  assert.equal(paint.tiles.get(pending).rev, 0);
  assert.deepEqual([...paint.tiles.get(pending).bytes.slice(0, 4)], [51, 68, 187, 2]);
  assert.deepEqual(paint.tiles.get(0).bytes, room.tiles.get(0).bytes);
  paint.lastAt = 0;
  paint.pixel(0, -32, 0x11aa77, 255);
  paint.finish();
  paint.mergeTiles(unpackPage(gunzipSync(await page.bytes), [0, 1, 3]));
  assert.deepEqual(paint.tiles.get(0).bytes, room.tiles.get(0).bytes);
  assert.equal(paint.tiles.get(pending).bytes[0], 17);
  assert.deepEqual(paint.tiles.get(pending).bytes.slice(4),room.tiles.get(pending).bytes.slice(4),
    'unpainted pixels beneath a prediction sharpen while the stroke is in flight');
  assert.equal(paint.tiles.get(keyOf(-32,0)).rev, 1);
  paint.restoredThrough = 1;
  assert.equal(openBowl(paint, '/bowl-paint/boot/1/2'), paint);
  assert.equal(paint.pending.size, 0);
  assert.deepEqual(paint.tiles.get(pending).bytes, room.tiles.get(pending).bytes);
  for (const next of [undefined, '/bowl-paint/boot/2/1', '/bowl-paint/new/1/1'])
    assert.equal(openBowl(paint, next).tiles.size, 0, 'a scrub or restart discards all stale paint');
});

test('reconnecting before the last region retains the preview and resumes only missing or changed regions', async t => {
  const store = new BowlPaintStore(), room = store.map, requests = [], messages = [];
  for (const x of [100,512,920]) room.pixel(x,512,0x44aaff,255);
  room.finish();
  const socket = {readyState:1,url:'ws://localhost/rax/play',send:raw=>messages.push(JSON.parse(raw))};
  const base = '/bowl-paint/boot/1/';
  const offer = () => ({snapshot:base+room.revision, pages:store.manifest()});
  const paint = openBowl(null,offer().snapshot);
  const first = new AbortController();
  const centre = pageOf(keyOf(512,512));
  t.mock.method(globalThis,'fetch',async address => {
    const index = address.pathname.split('/').at(-2);
    requests.push(index);
    const part = index === 'preview' ? store.preview() : store.page(Number(index));
    if (requests.length === 3) first.abort();
    return new Response(gunzipSync(await part.bytes));
  });
  await loadBowl(socket,paint,offer(),first.signal);
  assert.equal(paint.restoredThrough,undefined);
  assert.equal(paint.loading,false);
  assert.equal(paint.regions[centre],1);
  assert.equal(paint.tiles.get(keyOf(100,512)).rev,0);
  assert.equal(messages.some(m=>m.type==='bowl-restored'),false);
  requests.length = 0;
  assert.equal(openBowl(paint,offer().snapshot),paint);
  await loadBowl(socket,paint,offer(),new AbortController().signal);
  assert.equal(requests.length,2);
  assert.ok(!requests.includes('preview') && !requests.includes(String(centre)));
  assert.equal(paint.restoredThrough,1);
  requests.length = 0;
  room.pixel(512,512,0xaa22ff,255);
  room.finish();
  await loadBowl(socket,openBowl(paint,offer().snapshot),offer(),new AbortController().signal);
  assert.deepEqual(requests,[String(centre)]);
  assert.equal(paint.restoredThrough,2);
  for (const [id,tile] of room.tiles) assert.deepEqual(paint.tiles.get(id).bytes,tile.bytes);
  assert.equal(openBowl(paint,'/bowl-paint/boot/2/3').tiles.size,0);
});

test('a dense roof uses one GPU write per layer, then just the edited tile', () => {
  const room = new BowlPaint(), local = new LocalBowlPaint();
  for (let i = 0; i < 160; i++)
    room.pixel((i % 32) * 32 + 3, Math.floor(i / 32) * 32 + 8, 0xc020ff + i, 240);
  room.pixel(-32, -32, 0xa10034, 180);
  room.finish();
  for (const id of room.tiles.keys()) local.apply(room.packet(id));
  let clears = 0;
  const gpu = new BowlUploads(true, () => clears++), writes = [];
  const draw = (surface, now) => {
    writes.length = 0;
    gpu.update(surface, (x, y, bytes, size) => writes.push({x, y, size, bytes}), now);
  };
  draw(local, 0);
  assert.deepEqual(writes.map(w => [w.x, w.y, w.size]), [[0, 0, BOWL_SIZE]]);
  const original = writes[0].bytes;
  for (const [id, tile] of room.tiles) {
    const slot = paintSlot(id), across = BOWL_SIZE / PAINT_TILE;
    const start = (Math.floor(slot / across) * BOWL_SIZE + slot % across) * PAINT_TILE;
    for (let row = 0; row < PAINT_TILE; row++) {
      const offset = 4 * (start + row * BOWL_SIZE);
      assert.deepEqual(original.subarray(offset, offset + 128), tile.bytes.subarray(128 * row, 128 * (row + 1)));
    }
  }
  room.weather();
  local.applyWash({revision:room.revision, ids:[...room.wash.before.keys()]}, 10);
  draw(local, 10);
  assert.deepEqual(writes.map(w => [w.y,w.size]), [[BOWL_SIZE,BOWL_SIZE]], 'reuse the original layer');
  assert.equal(gpu.washMix, 0);
  assert.notDeepEqual(writes[0].bytes, original);
  draw(local, 2100);
  assert.equal(writes.length, 0);
  room.pixel(0, 0, 0xaabbcc, 255);
  room.finish();
  local.apply(room.packet(0));
  draw(local, 2200);
  assert.deepEqual(writes.map(w => w.size), [PAINT_TILE]);
  draw(null, 2300);
  assert.equal(writes.length, 0);
  assert.equal(clears, 1, 'leaving clears both layers in one pass');
});

test('each sharpening region is one correctly pitched upload, including clipped edges', () => {
  const paint = new LocalBowlPaint(), gpu = new BowlUploads(true);
  const preview = {rev:0, bytes:new Uint8Array(PAINT_TILE*PAINT_TILE*4)};
  for (let id=0; id<PAINT_TILES; id++) paint.tiles.set(id,preview);
  paint.detail = {arrived:new Float64Array(PAGE_COUNT).fill(Infinity),tiles:new Map()};
  const writes = [];
  const write = (x,y,bytes,w,h = w) => writes.push({x,y,bytes,w,h});
  gpu.update(paint,write,0);
  assert.equal(writes.length,2);
  assert.equal(writes[0].bytes,writes[1].bytes,'the preview is assembled once');
  let pixels = 0, rectangles = 0;
  for (const [index, ids] of pageTiles.entries()) {
    const region = new Map();
    for (const id of ids) {
      const tile = new Uint32Array(PAINT_TILE*PAINT_TILE).fill(id+1);
      region.set(id,{rev:1,bytes:new Uint8Array(tile.buffer)});
    }
    mergeRegion(paint,index,region,100);
    writes.length = 0;
    gpu.update(paint,write,110);
    assert.equal(writes.length,1);
    const {x,y,bytes,w,h} = writes[0], data = new Uint32Array(bytes.buffer);
    assert.equal(data.length,w*h);
    assert.ok(y+h <= BOWL_SIZE && x+w <= BOWL_SIZE);
    pixels += data.length;
    if (w !== h) rectangles++;
    for (const id of ids) {
      const slot = paintSlot(id), across = BOWL_SIZE / PAINT_TILE;
      const at = (Math.floor(slot/across)*PAINT_TILE-y)*w + (slot%across)*PAINT_TILE-x;
      assert.equal(data[at],id+1);
      assert.equal(data[at+(PAINT_TILE-1)*(w+1)],id+1);
    }
  }
  assert.ok(rectangles > 0);
  assert.equal(pixels,BOWL_SIZE*BOWL_SIZE);
});
