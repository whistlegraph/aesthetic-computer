import test from 'node:test';
import assert from 'node:assert/strict';
import { BowlUploads } from '../bowl-texture.mjs';
import { LocalBowlPaint, PAINT_TILE, BOWL_SIZE, PAINT_TILES, paintSlot } from '../bowl-paint.mjs';

const T = PAINT_TILE;
function pixels(id) {
  const out = new Uint8Array(T*T*4);
  for (let k=0; k<out.length; k++) out[k] = (id*19 + k*37 + (k>>7)) & 255;
  return out;
}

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
