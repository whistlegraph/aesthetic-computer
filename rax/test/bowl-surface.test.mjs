import { test } from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, readFile, rm, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { gzipSync, gunzipSync } from 'node:zlib';
import { BOWL_COURT, BOWL_LIP, bowlHeight, bowlRings } from '../skate-bowl.mjs';
import { WALK } from '../bowl-walk.mjs';
import { flagstoneGround, flagstones } from '../flagstones.mjs';
import { extraRun, groundScale, paintScale, radiusAtRun, RIM_SCALE, stoneScale } from '../bowl-surface.mjs';
import { BowlPaint, PAINT_HALF, PAINT_SCALE, PAINT_SIZE, PAINT_TILES, BOWL_SIZE, V1_TILES, keyOf } from '../bowl-paint.mjs';
import { BowlPaintStore } from '../bowl-paint-store.mjs';
import { regionCache, surfaceCache } from '../bowl-cache.mjs';
import { loadBowl, openBowl, pageOf, pageTiles, packPage, unpackPage } from '../bowl-stream.mjs';
import { originalSamples } from '../bowl-samples.mjs';

const mid = PAINT_SIZE/2;
const at = (x,z) => {
  const k = paintScale(Math.hypot(x,z))*PAINT_SCALE;
  return [Math.floor(mid+x*k),Math.floor(mid+z*k)];
};
function sample(map,u,v) {
  const k = 4*((v & 31)*32+(u & 31));
  return [...(map.tiles.get(keyOf(u,v))?.bytes.slice(k,k+4) || [0,0,0,0])];
}

test('each cone has equal uphill and sideways pixel pitch, from the court through the walk', () => {
  const rings = [...bowlRings(PAINT_HALF), WALK.outer];
  assert.equal(paintScale(0),1);
  assert.equal(paintScale(BOWL_COURT),1);
  assert.equal(paintScale(WALK.outer),RIM_SCALE);
  assert.ok(WALK.outer*RIM_SCALE*PAINT_SCALE < BOWL_SIZE/2-1);
  for (let i=1; i<rings.length; i++) {
    const a = rings[i-1], b = rings[i], h = .00001;
    for (const r of [a,(a+b)/2,b]) {
      const q = r*paintScale(r);
      assert.ok(Math.abs(q*groundScale(q)-r) < 1e-9);
      assert.ok(Math.abs(radiusAtRun(r+extraRun(r))-r) < 1e-9);
      assert.ok(Math.abs((r+h)*paintScale(r+h)-q) < h*7, 'no seam at '+r);
      assert.ok(Math.abs((r-h)*paintScale(r-h)-q) < h*7, 'no seam at '+r);
    }
    const r=(a+b)/2;
    const dy = bowlHeight(r+h,0,PAINT_HALF) - bowlHeight(r-h,0,PAINT_HALF);
    const uphill = ((r+h)*paintScale(r+h)-(r-h)*paintScale(r-h))/Math.hypot(2*h,dy);
    assert.ok(Math.abs(uphill/paintScale(r)-1) < 1e-7,'distortion at '+r);
  }
  const start = rings.at(-4);
  assert.ok((BOWL_LIP*RIM_SCALE - start*paintScale(start))*PAINT_SCALE > 36);
});

test('the rendered stone faces meet at the lip and keep the grid square across the bank', () => {
  const mesh = flagstones(PAINT_HALF,(x,z)=>bowlHeight(x,z,PAINT_HALF),{
    court:BOWL_COURT, bowlPaint:true,
  });
  const diff = (a,b) => a.map((v,i)=>v-b[i]);
  const dot = (a,b) => a.reduce((s,v,i)=>s+v*b[i],0);
  let total = 0, distorted = 0, lip = 0;
  for (const tri of mesh) {
    const radii = tri.slice(0,3).map(([x,,z])=>Math.hypot(x,z));
    if (Math.max(...radii) <= BOWL_COURT) continue;
    if (radii.some(r=>Math.abs(r-BOWL_LIP)<1e-7)) lip++;
    assert.ok(Math.min(...radii) >= BOWL_LIP-1e-7 || Math.max(...radii) <= BOWL_LIP+1e-7);
    const uv = tri[4].map(([u,v],i)=>{
      const [x,y,z] = tri[i], [mx,mz] = flagstoneGround(u,v);
      const k = stoneScale(radii[i],y);
      assert.ok(Math.hypot(mx-x*k,mz-z*k) < 1e-9);
      return [mx,mz];
    });
    // Map two orthogonal texture steps onto the actual 3D triangle.
    // Its singular values give the two extreme stretches at any angle.
    const a=diff(tri[1],tri[0]), b=diff(tri[2],tri[0]);
    const d=diff(uv[1],uv[0]), e=diff(uv[2],uv[0]);
    const dx=a.map((v,i)=>v*e[1]-b[i]*d[1]), dz=a.map((v,i)=>b[i]*d[0]-v*e[0]);
    const xx=dot(dx,dx), zz=dot(dz,dz), span=Math.hypot(xx-zz,2*dot(dx,dz));
    const area = Math.sqrt(Math.max(0,dot(a,a)*dot(b,b)-dot(a,b)**2))/2;
    total += area;
    if (xx+zz+span > 1.1**2*(xx+zz-span)) distorted += area;
  }
  assert.ok(lip > 100 && total > 400);
  assert.ok(distorted/total < .05, 'more than 10% anisotropy across '+distorted/total+' of the bank');
});

test('a fine line reaches both ends across the steepest ring in every quadrant', () => {
  for (let turn=0; turn<16; turn++) {
    const angle=turn*Math.PI/8;
    const point = r => ({x:r*Math.cos(angle), z:r*Math.sin(angle)});
    const paint = new BowlPaint();
    paint.line(point(13.42),point(13.73),.045,0x309cff,255);
    for (let r=13.42; r<=13.73; r+=.001) {
      const {x,z}=point(r);
      assert.ok(sample(paint,...at(x,z))[3] > 0, 'gap at '+r+' on turn '+turn);
    }
    assert.equal(sample(paint,...at(point(13.26).x,point(13.26).z))[3],0);
  }
});

test('every old texel has one independent centre, and every new tile has a unique address', () => {
  const seen = new Uint8Array(V1_TILES*1024), refs = new Int32Array(1024);
  for (let id=0; id<PAINT_TILES; id++) {
    originalSamples(id,refs,true);
    for (const ref of refs) if (ref >= 0) seen[ref]++;
  }
  assert.equal(seen.findIndex(count => count !== 1),-1);
});

test('a warm renderer can pause the first bank lookup without exposing a partial tile', async () => {
  const {originalSamples:cold} = await import('../bowl-samples.mjs?incremental');
  const out = new Int32Array(1024), expected = new Int32Array(1024);
  for (const [x,z] of [[0,13.54],[-9.5,-9.5],[13.54,0]]) {
    const id = keyOf(...at(x,z));
    originalSamples(id,expected);
    out.fill(-2);
    let steps = 0;
    while (!cold(id,out,false,-1)) {
      assert.ok(out.every(n=>n===-2));
      assert.ok(++steps<100);
      // An incoming patch still needs to finish synchronously.
      if (x<0) assert.ok(cold(id,new Int32Array(1024)));
    }
    if (x===0) assert.ok(steps>1);
    assert.deepEqual(out,expected);
  }
});

test('the surface predictor is lossless for all opacities, including repeated and independent pixels', () => {
  const index = pageOf(keyOf(...at(13.54,0)));
  const rows = pageTiles[index].map((id,n) => {
    const bytes = new Uint8Array(4096);
    for (let p=0; p<1024; p++) {
      const a = p+n, k = p*4;
      bytes[k] = a*181;
      bytes[k+1] = (a*a) >> 4;
      bytes[k+2] = p & 2 ? a*71 : 19;
      bytes[k+3] = a;
    }
    return [id,{rev:n+1,bytes}];
  });
  assert.ok(rows.length > 36);
  assert.deepEqual(unpackPage(packPage(rows),[index,rows.length,rows.length]),new Map(rows));
});

async function folder(t) {
  const dir = await mkdtemp(join(tmpdir(),'rax-surface-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  return dir;
}
const packets = map => [...map.tiles.keys()].map(id=>map.packet(id));

test('a v1 checkpoint migrates once, including original edges and diagonal ties, and stays scrubbed', async t => {
  const dir = await folder(t), file = join(dir,'bowl-paint-v1.json.gz');
  const old = new BowlPaint(), marks = [[0,0],[487,8],[-125,-455],[-126,-455],[0,-599],[-593,2],[404,430],[607,607],[-608,-608]];
  for (const [i,[x,z]] of marks.entries()) {
    old.pixel(mid+x,mid+z,0xc81033+i*19,175+i);
    old.finish();
  }
  const saved = gzipSync(JSON.stringify(packets(old)));
  await writeFile(file,saved);
  const store = new BowlPaintStore(dir);
  await store.load();
  assert.equal(store.map.revision,old.revision);
  const view = store.flatView().map;
  for (const [x,z] of marks) {
    const before = sample(old,mid+x,mid+z);
    assert.deepEqual(sample(store.map,...at((x+.5)/PAINT_SCALE,(z+.5)/PAINT_SCALE)),before);
    assert.deepEqual(sample(view,mid+x,mid+z),before);
  }
  const next = new BowlPaintStore(dir);
  await next.load();
  assert.deepEqual(next.offer(),store.offer());
  const [x,z]=marks[2];
  store.map.pixel(...at((x+.5)/PAINT_SCALE,(z+.5)/PAINT_SCALE),0x00ff66,255);
  store.map.finish();
  assert.deepEqual(sample(store.flatView().map,mid+x,mid+z),[0,255,102,255]);
  assert.deepEqual(sample(view,mid+x-1,mid+z),sample(old,mid+x-1,mid+z));
  store.map.clear();
  assert.equal(store.flatView().map.tiles.size,0);
  await store.save();
  assert.deepEqual(JSON.parse(gunzipSync(await readFile(store.path))),[]);
  const blank = new BowlPaintStore(dir);
  await blank.load();
  assert.equal(blank.map.tiles.size,0);
  assert.deepEqual(await readFile(file),saved);
  const decks = new BowlPaintStore(dir,true);
  await decks.load();
  assert.equal(decks.map.tiles.size,0);
  assert.match(decks.path,/platform-paint-v1/);
});

test('a broken checkpoint never causes a silent downgrade or overwrite of v1', async t => {
  const dir = await folder(t), old = join(dir,'bowl-paint-v1.json.gz');
  const blank = gzipSync('[]'), invalid = gzipSync('[[0,1,"bad"]]');
  await writeFile(old,invalid);
  const store = new BowlPaintStore(dir);
  await assert.rejects(store.load(),/Invalid bowl paint/);
  await assert.rejects(readFile(store.path),{code:'ENOENT'});
  await writeFile(old,blank);
  await writeFile(store.path,invalid);
  await assert.rejects(new BowlPaintStore(dir).load(),/Invalid bowl paint/);
  assert.deepEqual(await readFile(old),blank);
  assert.deepEqual(await readFile(store.path),invalid);
});

test('an intact pre-deploy cache converts to the same painting and still needs a server digest', async t => {
  const dir=await folder(t), old = new BowlPaintStore();
  for (let x=-574;x<600;x+=30) old.map.pixel(512+x,511,0xcca900,191);
  old.map.finish();
  await writeFile(join(dir,'bowl-paint-v1.json.gz'),gzipSync(JSON.stringify(packets(old.map))));
  const store = new BowlPaintStore(dir);
  await store.load();
  let saved;
  const cache = regionCache(null,record=>saved=record);
  for (const page of old.manifest()) cache.write(page,new Map([...old.map.tiles].filter(([id])=>pageOf(id)===page[0])));
  cache.commit('https://example.org/bowl-paint/old/1/');
  delete saved.layout;
  const upgraded = surfaceCache(saved);
  const snapshot='/bowl-paint/new/1/'+store.map.revision;
  const methods = [];
  const socket={url:'wss://example.org/play', readyState:1, send:data=>methods.push(JSON.parse(data).type)};
  let requests=0;
  t.mock.method(globalThis,'fetch',async ()=>{requests++;return new Response(null,{status:503});});
  const paint = openBowl(null,snapshot);
  await loadBowl(socket,paint,{snapshot,...store.offer()},new AbortController().signal,false,Promise.resolve(regionCache(upgraded,()=>{})));
  assert.equal(requests,0);
  assert.ok(methods.includes('bowl-restored'));
  assert.equal(paint.tiles.size,store.map.tiles.size);
  for (const [id,tile] of store.map.tiles) assert.deepEqual(paint.tiles.get(id).bytes,tile.bytes);
  const incomplete = openBowl(null,snapshot);
  await loadBowl(socket,incomplete,{snapshot,pages:store.manifest()},new AbortController().signal,false,Promise.resolve(regionCache(upgraded,()=>{})));
  assert.ok(requests>0);
});
