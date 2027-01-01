import test from 'node:test';
import assert from 'node:assert/strict';
import { BankGrain, BowlUploads, flakeTile, glowShader } from '../bowl-texture.mjs';
import { LocalBowlPaint, PAINT_TILE, BOWL_SIZE, PAINT_TILES, paintSlot, keyOf, settledAlpha } from '../bowl-paint.mjs';
import { originalSamples } from '../bowl-samples.mjs';
import { GLOW_INK } from '../skate-bowl.mjs';

test('glow keeps its four samples with a constant WGSL offset for Gecko', () => {
  const gpu = glowShader(true), gl = glowShader(false);
  assert.match(gpu, /const d=vec2f\(/);
  assert.equal(gpu.match(/textureSampleLevel\(glowMap/g).length, 4);
  assert.match(gl, /vec2 d=vec2\(/);
  assert.equal(gl.match(/textureLod\(glowMap/g).length, 4);
});

const T = PAINT_TILE;
function pixels(id) {
  const out = new Uint8Array(T*T*4);
  for (let k=0; k<out.length; k++) out[k] = (id*19 + k*37 + (k>>7)) & 255;
  return out;
}

function imported(id) {
  const refs=new Int32Array(T*T), bytes=new Uint8Array(T*T*4);
  originalSamples(id,refs);
  for (const [i,ref] of refs.entries()) {
    bytes[4*i] = ref*173;
    bytes[4*i+1] = (ref*39)>>>4;
    bytes[4*i+2] = ref>>>3;
    bytes[4*i+3] = settledAlpha(ref>>10,ref&1023);
  }
  return bytes;
}

test('old spray breaks up at the lip without moving original centres, fresh paint or transparent points', () => {
  const map=new LocalBowlPaint(), id=keyOf(518,-70), bytes=imported(id);
  const centres=new Int32Array(T*T);
  originalSamples(id,centres,true);
  const wet=centres.indexOf(-1), clear=centres.indexOf(-1,wet+1);
  assert.ok(wet>=0 && clear>wet);
  bytes.set([255,20,147,255],4*wet);
  bytes.fill(0,4*clear,4*clear+4);
  map.install(id,{rev:1,bytes});
  const tile=map.tiles.get(id);
  for (const washed of [false,true]) {
    if (washed) {
      map.applyWash({revision:2,ids:[id]});
      map.fade=null;
    }
    const ink=map.tiles.get(id), original=ink.bytes.slice();
    const grain=new BankGrain();
    grain.advance(map);
    const visible=grain.read(id,ink);
    assert.deepEqual(ink.bytes,original);
    const a=new Uint32Array(original.buffer), b=new Uint32Array(visible.buffer);
    let moved=0;
    for (let i=0; i<T*T; i++) if (a[i]!==b[i]) {
      assert.equal(centres[i],-1);
      assert.notEqual(i,wet);
      assert.notEqual(i,clear);
      moved++;
    }
    assert.ok(moved>100,'disperse inherited streaks');
    assert.deepEqual(a.slice().sort(),b.slice().sort(),'preserve every RGBA value');
    const other=new BankGrain();
    other.advance(map);
    assert.deepEqual(other.read(id,ink),visible);
  }
  assert.deepEqual(tile.bytes,bytes);
});

test('a display refinement follows the first upload, yields to edits and stops at a scrub', () => {
  const map=new LocalBowlPaint(), uploads=new BowlUploads(true);
  const lip=keyOf(512,1090), court=keyOf(512,512), deck=keyOf(514,1200);
  for (const id of [lip,court,deck]) map.install(id,{rev:1,bytes:imported(id)});
  const writes=[], draw=()=>uploads.updateMetal(map,(x,y,bytes)=>writes.push(bytes.slice()));
  draw();
  assert.equal(writes.length,3);
  assert.deepEqual(writes[0],flakeTile(map.tiles.get(lip).bytes));
  map.loading=true;
  draw();
  assert.equal(writes.length,3);
  map.loading=false;
  draw();
  assert.equal(writes.length,4);
  const grain=new BankGrain();
  grain.advance(map);
  assert.deepEqual(writes[3],flakeTile(grain.read(lip,map.tiles.get(lip))));
  draw();
  assert.equal(writes.length,4,'no further uploads on a stationary frame');
  const mark=imported(lip);
  for (let i=3;i<mark.length;i+=4) mark[i]=252;
  map.install(lip,{rev:2,bytes:mark});
  draw(); draw();
  assert.equal(writes.length,5);
  assert.deepEqual(writes.at(-1),flakeTile(mark));
  map.clear();
  draw(); draw();
  assert.equal(writes.length,8);
  assert.ok(writes.slice(-3).every(t=>t.every(v=>!v)));
});

test('restores pace new tiles, preserve edits and reuse the previous atlas across washes', () => {
  const map = new LocalBowlPaint();
  const half = BOWL_SIZE*BOWL_SIZE*4;
  const atlas = new Uint8Array(2*half), expected = new Uint8Array(atlas.length);
  let writes = 0, clears = 0;
  const uploads = new BowlUploads(true, () => { atlas.fill(0); clears++; });
  function put(target, x, y, bytes, w=T, h=w) {
    assert.equal(bytes.length,4*w*h);
    for (let r=0; r<h; r++)
      target.set(bytes.subarray(4*r*w, 4*(r+1)*w), 4*((y+r)*BOWL_SIZE+x));
  }
  function draw(now) {
    writes = 0;
    uploads.update(map, (x,y,bytes,w,h) => { writes++; put(atlas,x,y,bytes,w,h); }, now);
    return writes;
  }
  function check(high) {
    expected.fill(0);
    for (const [id,t] of map.tiles) {
      const slot = paintSlot(id);
      const x = slot*T%BOWL_SIZE, y = Math.floor(slot*T/BOWL_SIZE)*T;
      put(expected,x,y+(high ? BOWL_SIZE : 0),t.bytes);
      if (map.fade) put(expected,x,y+(high ? 0 : BOWL_SIZE),map.beforeWash(id,t.bytes));
    }
    assert.equal(Buffer.compare(atlas, expected), 0);
  }
  map.install(0,{rev:1,bytes:pixels(0)});
  assert.equal(draw(0),1);
  for (let id=PAINT_TILES-1; id>0; id--) if (id%17)
    map.install(id,{rev:1,bytes:pixels(id)});
  assert.equal(draw(1),256);
  map.install(0,{rev:2,bytes:pixels(18)});
  map.install(17,{rev:-1,bytes:pixels(17)});
  assert.equal(draw(2),258);
  assert.equal(uploads.seen.get(0).rev,2);
  assert.equal(uploads.seen.get(17).rev,-1);
  for (let i=0; i<6; i++) assert(draw(3+i)<=256);
  assert.equal(draw(10),0);
  check(false);

  map.applyWash({revision:3,ids:[...map.tiles.keys()]},100);
  assert.equal(draw(100),1,'one upload to the unused half of the atlas');
  assert.equal(uploads.washMix,0);
  check(true);
  assert.equal(draw(1100),0);
  assert.equal(uploads.washMix,.5);
  const edited = map.tiles.get(0).bytes.slice();
  edited[0] ^= 255;
  map.install(0,{rev:4,bytes:edited});
  assert.equal(draw(1200),2);
  check(true);
  assert.equal(draw(2200),0);
  assert.equal(uploads.washMix,1);

  // A tile arriving between the last draw and the next wash needs both halves.
  map.install(0,{rev:5,bytes:pixels(4)});
  map.applyWash({revision:6,ids:[...map.tiles.keys()]},2300);
  assert.equal(draw(2300),2,'one upload and the missing pre-wave tile');
  assert.equal(uploads.washMix,1);
  check(false);
  map.clear();
  assert.equal(draw(2400),0);
  assert.equal(clears,1);
  check(false);
  assert.equal(draw(2401),0);
  assert.equal(clears,1);
});

test('glow follows both halves of a dense wash and a complete scrub', () => {
  const map = new LocalBowlPaint(), writes = [];
  let clears = 0;
  const uploads = new BowlUploads(true, () => clears++);
  const draw = () => uploads.updateMetal(map, (x,y,bytes,w,h,glow) => {
    assert.equal(glow.length,w*h/16);
    writes.push([x,y,w,h,glow.reduce((sum,v)=>sum+v,0)]);
  },null,1);
  const ink = new Uint8Array(T*T*4);
  ink.set([GLOW_INK>>16,GLOW_INK>>8&255,GLOW_INK&255,255],ink.length-4);
  for (let id=0; id<130; id++) map.install(id,{rev:1,bytes:ink});
  draw();
  assert.deepEqual(writes.pop(),[0,0,BOWL_SIZE,BOWL_SIZE,130*15]);
  for (const [revision,offset,amount] of [[2,BOWL_SIZE,11],[3,0,8]]) {
    map.applyWash({revision,ids:[...map.tiles.keys()]},Infinity);
    draw();
    assert.deepEqual(writes.pop(),[0,offset,BOWL_SIZE,BOWL_SIZE,130*amount]);
    assert.equal(uploads.washMix,offset ? 0 : 1);
    map.fade.start=performance.now()-2500;
    draw();
    assert.equal(uploads.washMix,offset ? 1 : 0);
    assert.equal(writes.length,0);
  }
  map.clear();
  draw();
  assert.equal(clears,1);
  assert.equal(uploads.uniforms[6],0);
});

test('an expired preview removes only that tile, including at the edge of the walkway', () => {
  const map = new LocalBowlPaint(), uploads = new BowlUploads(true);
  map.install(0,{rev:1,bytes:pixels(0)});
  map.install(PAINT_TILES-1,{rev:-1,bytes:pixels(1)});
  map.pending.set(PAINT_TILES-1,{until:10});
  const writes = [];
  const draw = () => uploads.update(map, (x,y,bytes) => writes.push(bytes));
  draw();
  assert.equal(writes.length,2);
  map.expire(11);
  draw();
  assert.equal(writes.length,3);
  assert(writes[2].every(v=>!v));
});
