import test from 'node:test';
import assert from 'node:assert/strict';
import { BOWL_SIZE, PAINT_PAD, PAINT_TILE, PAINT_TILES, LocalBowlPaint, keyOf } from '../bowl-paint.mjs';
import { BowlUploads, canvasInk } from '../bowl-texture.mjs';
import { fallingInk, inkImpact } from '../bowl-drop.mjs';
import { WALK } from '../bowl-walk.mjs';

function painted() {
  const paint = new LocalBowlPaint();
  const bytes = new Uint8Array(PAINT_TILE * PAINT_TILE * 4);
  for (let i=0; i<bytes.length; i+=4) bytes.set([32, 72, 142, 184], i);
  for (let id=0; id<PAINT_TILES; id++) paint.tiles.set(id,{rev:1,bytes});
  paint.generation++;
  return paint;
}

test('the raised edge lands before the court and the paint finishes at the feet', () => {
  const arrival = (x,y) => inkImpact(x,0,y,.5,.5,0,0);
  assert.ok(arrival(14, WALK.y) < arrival(14, 0));
  assert.ok(arrival(14, 0) < arrival(8, 0));
  assert.ok(arrival(8, 0) < arrival(0, 0));
  assert.ok(arrival(0, 0) < 1);
});

test('cached paint can fall twice without changing a single tile or texture', () => {
  const paint = painted(), gpu = new BowlUploads(true), sample = new Float32Array(4);
  const generation = paint.generation;
  const writes = [];
  const draw = progress => {
    gpu.update(paint,(...args) => writes.push(args),0,
      progress == null ? null : {progress, x:0, z:0, eyeY:20});
    let count = 0;
    for (let j=0; j<BOWL_SIZE; j+=8) {
      const x = j-PAINT_PAD, y = 512, id = keyOf(x,y);
      canvasInk(sample, gpu.uniforms, paint, id, x, y, paint.tiles.get(id).bytes, (j%PAINT_TILE)*4);
      if (sample[3]) count++;
      if (progress == null || progress === 1) assert.deepEqual([...sample], [32,72,142,184]);
    }
    return count;
  };
  const all = draw(null);
  for (let life=0; life<2; life++) {
    assert.equal(draw(0),0);
    const half = draw(.5);
    assert.ok(half > 0 && half < all);
    assert.equal(draw(.5),half);
    assert.equal(draw(1),all);
  }
  assert.equal(writes.length,1);
  assert.equal(paint.generation,generation);
  assert.equal(paint.pending.size,0);
  assert.equal(paint.dirty.size,0);
});

test('only painted texels produce falling streaks, at repeatable world positions', () => {
  const paint = painted(), eye = {x:0,y:19,z:-4};
  const collect = progress => {
    const strokes = [];
    fallingInk(paint, {x:0,z:-4,progress}, eye, (...args) => strokes.push(args));
    return strokes;
  };
  const streaks = collect(.5);
  assert.ok(streaks.length > 0 && streaks.length < 1000);
  assert.deepEqual(collect(.5), streaks);
  for (const [a,b,c,colour] of streaks) {
    assert.equal(a[1],b[1]);
    assert.ok(a[1] > 0 && a[1] < eye.y && c[1] > a[1]);
    assert.equal(colour[2],0x20488e);
  }
  assert.equal(collect(0).length + collect(1).length,0);
  paint.tiles.get(0).bytes.fill(0);
  assert.equal(collect(.5).length,0);
});
