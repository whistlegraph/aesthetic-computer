import test from 'node:test';
import assert from 'node:assert/strict';
import { createPack, placeMarker } from '../hud-pack.mjs';

test('the compact Rax footer leaves the peer row and the pulse visible', () => {
  const pack = createPack(233, 194);
  pack.claim('portrait', { x: 4, y: 143, w: 28, h: 33 });
  pack.claim('handle', { x: 0, y: 176, w: 55, h: 14 });
  pack.claim('peers', { x: 55, y: 176, w: 39, h: 13 });
  pack.claim('profile-stats', { x: 37, y: 164, w: 44, h: 8 });
  const zoom = pack.reserve('zoom', 'bc', 123, 10);
  assert.deepEqual(zoom, { id: 'zoom', x: 55, y: 152, w: 123, h: 10 });
  const hint = { x: 184, y: 179, w: 44, h: 11 };
  assert.deepEqual(pack.place('intro', hint), { id: 'intro', ...hint });
  assert.deepEqual(pack.overlaps(), []);
});

test('a full or invalid request never leaves a phantom region', () => {
  const pack = createPack(80, 64, {safeX: 8, safeY: 4});
  for (const [w,h] of [[0,2],[1,-1],[NaN,1],[Infinity,4],[65,6],[1,57]]) {
    assert.equal(pack.reserve('too-large','br',w,h),null);
    assert.equal(pack.place('too-large',{x:4,y:5,w,h}),null);
  }
  assert.equal(pack.taken.length,0);
  assert(pack.reserve('all','bc',64,56));
  for (const corner of ['tl','tr','tc','bl','br','bc'])
    assert.equal(pack.reserve('extra',corner,1,1),null);
  assert.equal(pack.place('extra',{x:5,y:7,w:1,h:1}),null);
  assert.equal(pack.taken.length,1);
});

test('fixed strokes respect both packed and projected labels without blocking empty space', () => {
  const pack = createPack(120, 80);
  pack.claim('invite', {x:84,y:4,w:32,h:42});
  const avoid = [{x:40,y:18,w:38,h:12}];
  assert.equal(pack.clear({x:75,y:10,w:9,h:1},{avoid}),false);
  assert.equal(pack.clear({x:45,y:12,w:1,h:7},{avoid}),false);
  assert.equal(pack.clear({x:45,y:12,w:1,h:4},{avoid}),true);
  assert.equal(pack.taken.length,1);
  const hint = pack.place('hint',{x:71,y:14,w:24,h:8},{avoid});
  assert(hint && hint.y + hint.h + 2 <= avoid[0].y);
  assert.deepEqual(pack.overlaps(),[]);
});

test('centre columns escape to either side, retaining independent safe insets and clearance', () => {
  for (const side of ['l','r']) {
    const pack = createPack(120, 70, { safeX: 12, safeY: 3, gap: 2 });
    pack.reserve('panel', 'b'+side, 72, 64);
    const at = pack.reserve('meter','bc',22,10);
    assert.equal(at.x, side === 'l' ? 86 : 12);
    assert.equal(at.y,57);
    assert.deepEqual(pack.overlaps(), []);
  }
});

test('a failed placement means no clear grid position exists', () => {
  let seed = 37;
  const random = n => (seed = seed * 16807 % 2147483647) % n;
  for (let i=0; i<400; i++) {
    const width = 8+random(24), height = 8+random(16);
    const safeX = random(4), safeY = random(4), gap = random(4);
    const pack = createPack(width,height,{ safeX,safeY,gap });
    const obstacles = Array.from({length:random(9)},(_,k) =>
      pack.claim('anchor'+k,{x:random(width),y:random(height),w:1+random(10),h:1+random(9)}));
    const w = 1+random(12), h = 1+random(8);
    const fits = (x,y) => obstacles.every(b => x+w+gap<=b.x || x>=b.x+b.w+gap || y+h+gap<=b.y || y>=b.y+b.h+gap);
    const free = [];
    for (let y=safeY;y+h<=height-safeY;y++)
      for (let x=safeX;x+w<=width-safeX;x++) if (fits(x,y)) free.push([x,y]);
    const desired = { x: random(width), y: random(height), w,h };
    const nearest = placeMarker(width,height,desired,obstacles,gap,{safeX,safeY});
    const reserved = pack.reserve('row', ['tl','tc','tr','br','bc','bl'][i%6], w,h);
    for (const slot of [nearest,reserved]) {
      assert.equal(!!slot,free.length>0);
      if (slot) assert(free.some(([x,y])=>x===slot.x && y===slot.y));
    }
  }
});
