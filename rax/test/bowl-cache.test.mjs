import test from 'node:test';
import assert from 'node:assert/strict';
import { gunzipSync } from 'node:zlib';
import { mkdtemp, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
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
  assert.equal(regionCache(saved,assert.fail).candidate(base.replace('org','net').replace('boot','new'),page),undefined);
  assert.equal(regionCache({...saved,expires:0},assert.fail).candidate(base.replace('boot','new'),page),undefined);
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
  assert.deepEqual(calls,['page/'+index+'/1','page/'+index+'/since/1/3']);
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

test('a new server verifies the actual pixels, even across reordered checkpoints and reused revisions', async t => {
  const socket = {readyState:1, url:'wss://example.org/rax/play', send:raw=>messages.push(JSON.parse(raw))};
  const calls = [], messages = [];
  let store, saved;
  function checkpoint(tint, reverse) {
    const store = new BowlPaintStore(), room = store.map;
    const marks = [0,32,64,96,256,512,544,800,832,900,990];
    for (const x of reverse ? marks.reverse() : marks)
      room.pixel(x,512,x===512 ? tint : 0x111122,255);
    room.finish();
    return store;
  }
  t.mock.method(globalThis,'fetch',async url=>{
    const path = url.pathname.split('/');
    const preview = path.at(-2)==='preview';
    calls.push(preview ? 'preview' : +path.at(-2));
    const part = preview ? store.preview() : store.page(+path.at(-2));
    return new Response(gunzipSync(await part.bytes));
  });
  async function join(boot, {previous,proof=true,epoch=1}={}) {
    calls.length = messages.length = 0;
    const offer = {snapshot:'/bowl-paint/'+boot+'/'+epoch+'/'+store.map.revision,
      pages:store.manifest(), digests:proof ? store.digests() : undefined};
    const paint = openBowl(previous,offer.snapshot);
    const cache = !previous && regionCache(structuredClone(saved), row=>{saved=structuredClone(row);});
    assert.equal(paint.tiles.size,0,'no old pixels are visible before verification');
    await loadBowl(socket,paint,offer,new AbortController().signal,false,cache || undefined);
    assert.equal(messages.at(-1).type,'bowl-restored');
    assert.equal(messages.at(-1).snapshot,offer.snapshot);
    assert.equal(paint.restoredThrough,store.map.revision);
    assert.equal(paint.tiles.size,store.map.tiles.size);
    for (const [id, tile] of store.map.tiles) {
      assert.deepEqual(paint.tiles.get(id).bytes,tile.bytes);
      assert.equal(paint.tiles.get(id).rev,tile.rev);
    }
    return paint;
  }
  store = checkpoint(0x1155ff,false);
  const live = await join('first',{proof:false});
  const digests = store.digests();
  assert.equal(calls.length,store.manifest().length+1);
  store = checkpoint(0x1155ff,true);
  assert.deepEqual(store.digests(),digests);
  await join('second',{epoch:2});
  assert.deepEqual(calls,[], 'a warm tab with an older record needs no network reads');
  live.lastAt = 0;
  live.pixel(512,512,0xff2288,255);
  live.finish();
  const again = await join('second',{previous:live});
  assert.deepEqual(calls,[], 'in-place reconnect uses only the confirmed version beneath a pending spray');
  store = checkpoint(0x000066,false);
  assert.notEqual(store.digests()[index],digests[index]);
  assert.equal(store.digests().filter((hash,i)=>hash !== digests[i]).length,1);
  await join('third',{previous:again});
  assert.deepEqual(calls,[index], 'same revision and count, different ink');
  await join('third');
  assert.deepEqual(calls,[index]);
  saved.pages.get(index).tiles.get(centre).bytes[2] ^= 1;
  await join('fourth');
  assert.deepEqual(calls,[index], 'corrupt local pixels are never installed');
  await join('fifth',{proof:false});
  assert.equal(calls.length,store.manifest().length+1,'an older server cannot authorize reuse');
  await join('fifth',{epoch:2});
  assert.equal(calls.length,store.manifest().length+1,'a scrub in this process discards the entire surface');
});

test('live ink beats an asynchronous restart check and an aborted check cannot publish', async t => {
  const store = new BowlPaintStore();
  store.map.pixel(512,512,0xaaaa00,255);
  store.map.finish();
  const offer = {snapshot:'/bowl-paint/next/1/1',pages:store.manifest(),digests:store.digests()};
  const previous = openBowl(null,snapshot+'1');
  previous.apply(store.map.packet(centre));
  const messages = [];
  const socket = {readyState:1,url:'ws://localhost/play',send:raw=>messages.push(JSON.parse(raw))};
  t.mock.method(globalThis,'fetch',async()=>assert.fail('no fetch expected'));
  const real = crypto.subtle.digest.bind(crypto.subtle);
  let during;
  t.mock.method(crypto.subtle,'digest',async(...args)=>{
    during();
    return real(...args);
  });
  for (const cancel of [false,true]) {
    messages.length = 0;
    const ac = new AbortController(), paint = openBowl(previous,offer.snapshot);
    const live = {rev:2,bytes:new Uint8Array(4096).fill(42)};
    during = () => cancel ? ac.abort() : paint.install(centre,live);
    await loadBowl(socket,paint,offer,ac.signal);
    if (cancel) {
      assert.equal(paint.tiles.size,0);
      assert.deepEqual(messages.map(m=>m.type),['bowl-wash-ready']);
    } else {
      assert.equal(paint.tiles.get(centre),live);
      assert.equal(messages.at(-1).type,'bowl-restored');
    }
  }
});

test('one stalled digest only fetches the outstanding region, keeping every completed check', async t => {
  const store = new BowlPaintStore(), room = store.map;
  for (let x=0; x<1024; x+=32) room.pixel(x,512,0x1122ff,255);
  room.finish();
  const original = openBowl(null,snapshot+'1');
  original.mergeTiles(structuredClone(room.tiles));
  const offer = {snapshot:'/bowl-paint/again/1/1',pages:store.manifest(),digests:store.digests()};
  const paint = openBowl(original,offer.snapshot);
  const calls = [], messages = [];
  const socket = {readyState:1,url:'ws://localhost/play',send:raw=>messages.push(JSON.parse(raw))};
  let release;
  const blocked = new Promise(resolve=>{release=resolve;});
  const digest = crypto.subtle.digest.bind(crypto.subtle);
  t.mock.method(crypto.subtle,'digest',async (algorithm, data)=>{
    if (pageOf(new DataView(data.buffer).getUint16(0))===index) await blocked;
    return digest(algorithm,data);
  });
  t.mock.method(globalThis,'fetch',async url=>{
    calls.push(url.pathname);
    return new Response(gunzipSync(await store.page(index,1).bytes));
  });
  try {
    await loadBowl(socket,paint,offer,new AbortController().signal);
    assert.deepEqual(calls,['/bowl-paint/again/1/page/'+index+'/1']);
    assert.equal(messages.at(-1).type,'bowl-restored');
    for (const [id,tile] of room.tiles) assert.deepEqual(paint.tiles.get(id).bytes,tile.bytes);
  } finally {release();}
});

test('a cold visitor and a returning one can share the first edit after a restart', async t => {
  const dir = await mkdtemp(join(tmpdir(),'rax-first-patch-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const original = new BowlPaintStore(dir);
  await original.load();
  for (let i=-2; i<=2; i++) original.map.pixel(512+i*32,512,0x11bbdd,255);
  original.map.finish();
  const [first] = original.manifest();
  assert.deepEqual(first,[index,1,5]);
  let saved;
  const cache = regionCache(null, record=>{saved=structuredClone(record);});
  cache.write(first,original.map.tiles);
  cache.commit(base);
  await original.save();

  const store = new BowlPaintStore(dir);
  await store.load();
  const oldHash = store.digests()[index];
  assert.equal(store.pages.get(index).bytes,undefined,'no unused compression job on boot');
  store.map.pixel(512,512,0x11ff99,245);
  store.map.finish();
  const offer = {snapshot:'/bowl-paint/new/1/2',pages:store.manifest(),digests:store.digests()};
  assert.deepEqual(offer.pages,[[index,2,5,1,5,1,oldHash]]);
  assert.notEqual(offer.digests[index],oldHash);
  const requests = [];
  t.mock.method(globalThis,'fetch',async url=>{
    const [group,address,since,version] = url.href.split('/page/')[1].split('/');
    const part = store.page(+group,+(version || address),+(since || 0));
    requests.push([address,part.count]);
    return new Response(gunzipSync(await part.bytes));
  });
  async function enter(saved) {
    let complete;
    const socket = {readyState:1,url:'wss://example.org/rax/play',send:raw=>{complete=JSON.parse(raw);}};
    const paint = openBowl(null,offer.snapshot);
    let written;
    await loadBowl(socket,paint,offer,new AbortController().signal,false,
      regionCache(saved,record=>{written=record;}));
    assert.equal(complete.type,'bowl-restored');
    assert.equal(written.pages.get(index).version,2);
    for (const [id,tile] of store.map.tiles) assert.deepEqual(paint.tiles.get(id).bytes,tile.bytes);
    assert.equal(paint.tiles.size,5);
  }
  await Promise.all([enter(null),enter(saved)]);
  assert.deepEqual(requests,[['1',5],['since',1]]);
  assert.equal(store.page(index,2,1).count,1);
  store.map.clear();
  assert.equal(store.page(index,2,1),null);
});

test('replay verified waves across reload and restart, downloading only the region with a missed edit', async t => {
  const store = new BowlPaintStore(), room = store.map;
  // A faint tile settles before the others, so a single revision for the
  // entire page would give the right picture with the wrong tile history.
  for (let x=0; x<1024; x+=32)
    room.pixel(x,512,x===544 ? 0x777777 : 0xff3300,x===544 ? 100 : 255);
  room.finish();
  let saved;
  const disk = regionCache(null, record=>{saved=structuredClone(record);});
  const original = openBowl(null,snapshot+'1');
  for (const page of store.manifest()) {
    const tiles = new Map([...room.tiles].filter(([id])=>pageOf(id)===page[0]));
    disk.write(page,tiles);
    original.mergeTiles(structuredClone(tiles));
  }
  original.restoredThrough = 1;
  disk.commit(base);
  const pristine = structuredClone(saved);
  const calls = [], messages = [];
  const socket = {readyState:1,url:'wss://example.org/rax/play',send:raw=>messages.push(JSON.parse(raw))};
  t.mock.method(globalThis,'fetch', async url=>{
    const [group,version] = url.href.split('/page/')[1].split('/');
    calls.push(+group);
    return new Response(gunzipSync(await store.page(+group,+version).bytes));
  });
  async function join(boot, {previous, washes=room.wash?.recent, expected=[]}={}) {
    calls.length = messages.length = 0;
    const offer = {snapshot:'/bowl-paint/'+boot+'/1/'+room.revision, pages:store.manifest(),
      digests:store.digests(), washes};
    const paint = openBowl(previous,offer.snapshot);
    let written;
    const cache = previous ? undefined : regionCache(saved, record=>{written=record;});
    await loadBowl(socket,paint,offer,new AbortController().signal,false,cache);
    assert.equal(messages.at(-1).type,'bowl-restored');
    assert.deepEqual(calls,expected);
    assert.equal(paint.tiles.size,room.tiles.size);
    for (const [id, tile] of room.tiles) {
      const got = paint.tiles.get(id);
      assert.equal(got.rev,tile.rev);
      assert.deepEqual(got.bytes,tile.bytes);
      if (cache) {
        const row = written.pages.get(pageOf(id));
        assert.deepEqual(row.tiles.get(id).bytes,tile.bytes);
        assert.equal(row.tiles.get(id).rev,tile.rev);
      }
    }
    return paint;
  }
  room.weather();
  await join('boot');
  await join('new',{washes:[]}); // One breaker before a checkpoint with no history.
  await join('new',{previous:original,washes:[]});
  assert.deepEqual(saved,pristine,'the check never edits the saved pixels');
  assert.equal(original.tiles.get(centre).rev,1);

  room.weather();
  await join('boot');
  await join('new',{previous:original});
  await join('new',{washes:[]});
  await join('new',{previous:original,washes:[]});
  // A genuine brush edit between two breakers cannot be guessed.
  room.pixel(512,512,0x33ccff,255);
  room.finish();
  room.weather();
  assert.deepEqual(room.wash.recent,[2,3,5]);
  await join('boot',{expected:[index]});
  await join('new',{expected:[index]});
  assert.deepEqual(saved,pristine);
  await join('boot',{previous:original,expected:[index]});
  for (let i=0; i<9; i++) {
    room.pixel(512,512,0x0000ff,255);
    room.finish();
    room.weather();
  }
  assert.equal(room.wash.recent.length,5);
  room.clear();
  assert.equal(room.wash,null);
});

test('a copy older than the checkpoint needs just one verified patch, including newly painted tiles', async t => {
  const store = new BowlPaintStore(), room = store.map;
  const spot = n => [448 + (n%3)*32,448 + Math.floor(n/3)*32];
  for (let i=0; i<8; i++) room.pixel(...spot(i),0x2266ee,255);
  room.finish();
  const old = structuredClone(room.tiles);
  let saved;
  const disk = regionCache(null, record=>{saved=structuredClone(record);});
  disk.write([index,1,8],old);
  disk.commit(base);
  for (const i of [1,2,8]) room.pixel(...spot(i),0xff88ee,255);
  room.finish();
  room.pixel(...spot(3),0x888888,255);
  room.finish();
  room.pixel(...spot(4),0xffff11,255);
  room.finish();
  const offered = store.offer();
  assert.equal(store.offer(),offered);
  assert.deepEqual(offered.pages,[[index,4,9]]);
  assert.deepEqual(offered.patches[index],[[3,1],[2,2],[1,5]]);
  assert.equal(store.page(index,4,42),null);
  for (const [since,changed] of offered.patches[index]) {
    const part = store.page(index,4,since);
    assert.equal(part.count,changed);
    assert.equal(store.page(index,4,since),part);
  }
  const requests = [], messages = [];
  const socket = {readyState:1,url:'wss://example.org/rax/play',send:raw=>messages.push(JSON.parse(raw))};
  let damaged, active;
  t.mock.method(globalThis,'fetch',async url=>{
    const path = url.href.split('/page/')[1];
    const [,address,since] = path.split('/');
    requests.push(path);
    const part = store.page(index,4,+(since || 0));
    const bytes = gunzipSync(await part.bytes);
    if (address==='since' && damaged) bytes[bytes.length-1] ^= 1;
    if (active) assert.equal(active.tiles.size,0,'unchecked pixels cannot appear before the full fallback');
    return new Response(bytes);
  });
  async function join(boot, {memory=false, corrupt=false, damage=false, expectFull=false}={}) {
    requests.length = messages.length = 0;
    damaged = damage;
    const record = structuredClone(saved);
    if (corrupt) record.pages.get(index).tiles.get(keyOf(...spot(0))).bytes[0] ^= 1;
    const previous = memory && openBowl(null,snapshot+'1');
    if (previous) previous.mergeTiles(structuredClone(old));
    const offer = {...offered,snapshot:'/bowl-paint/'+boot+'/1/4'};
    const paint = openBowl(previous || null,offer.snapshot);
    active = paint;
    let savedAgain;
    const cache = memory ? undefined : regionCache(record,row=>{savedAgain=row;});
    await loadBowl(socket,paint,offer,new AbortController().signal,false,cache);
    assert.equal(messages.at(-1).type,'bowl-restored');
    assert.equal(paint.tiles.size,9);
    for (const [id,tile] of room.tiles) {
      assert.deepEqual(paint.tiles.get(id).bytes,tile.bytes);
      assert.equal(paint.tiles.get(id).rev,tile.rev);
      if (cache) assert.deepEqual(savedAgain.pages.get(index).tiles.get(id).bytes,tile.bytes);
    }
    if (previous) assert.deepEqual(previous.tiles,old);
    const patch = index+'/since/1/4';
    assert.deepEqual(requests,damage || corrupt || expectFull ? [patch,index+'/4'] : [patch]);
  }
  await join('boot');
  await join('new',{memory:true});
  await join('new');
  await join('new',{damage:true});
  await join('new',{corrupt:true});
  const digest = crypto.subtle.digest.bind(crypto.subtle);
  // The patch can arrive while the browser is still drawing its first frames.
  const busy = t.mock.method(crypto.subtle,'digest',async (...args) => {
    const hash = digest(...args);
    if (requests.length) await new Promise(resolve=>setTimeout(resolve,225));
    return hash;
  });
  await join('new');
  busy.mock.restore();
  const delayed = t.mock.method(crypto.subtle,'digest',(...args) =>
    requests.length ? new Promise(()=>{}) : digest(...args));
  // The base check completes, but a stuck patch check needs a full page.
  await join('new',{expectFull:true});
  delayed.mock.restore();
  room.clear();
  assert.equal(store.page(index,4,1),null,'a scrub retires every optional patch');
});
